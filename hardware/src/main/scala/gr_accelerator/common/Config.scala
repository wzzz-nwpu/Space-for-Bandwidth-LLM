package gr_accelerator.common

import chisel3._
import chisel3.util._

case class GRDecoderConfig(
    grChunkWidth: Int,
    grKInWidth: Int,
    grKValWidth: Int,
    grFastPathMaxBits: Int,
    grQMax: Int,
    grQStreamWidth: Int,
    grQValWidth: Int,
    grRValWidth: Int,
    grMappedDeltaWidth: Int,
    grLengthWidth: Int
)

object GRDecoderConfig {
    def create(
        grChunkWidth: Int = 20,
        grKInWidth: Int = 1,
        grFastPathMaxBits: Int = 6,
        grQMax: Int = 15
    ): GRDecoderConfig = {
        val grKValWidth = 2
        val grQStreamWidth = grQMax + 1
        val grQValWidth = log2Ceil(grQMax + 1)
        val grRValWidth = 2
        val grMappedDeltaWidth = 5
        val grLengthWidth = log2Ceil(grChunkWidth + 1)

        GRDecoderConfig(
          grChunkWidth,
          grKInWidth,
          grKValWidth,
          grFastPathMaxBits,
          grQMax,
          grQStreamWidth,
          grQValWidth,
          grRValWidth,
          grMappedDeltaWidth,
          grLengthWidth
        )
    }

    val default: GRDecoderConfig = create()
}

case class GRDecoderCoreParams(
    grDecoderConfig: GRDecoderConfig,

    groupSize: Int,
    weightWidth: Int,
    zpWidth: Int,

    streamFetchWidth: Int,
    internalBufferWidth: Int,

    metaGroupIndexWidth: Int,
    streamAddrWidth: Int,
    outputSramAddrWidth: Int,
    groupCountWidth: Int,
    bufferValidBitsWidth: Int,
    streamFetchWidthBytes: Int,
    groupBitOffsetWidth: Int,
    useSingleCycleLoop: Boolean
)

object GRDecoderCoreParams {
    def apply(
        grDecoderConfig: GRDecoderConfig = GRDecoderConfig.default,
        groupSize: Int = 512,
        weightWidth: Int = 4,
        zpWidth: Int = 8,
        streamFetchWidth: Int = 64,
        internalBufferWidth: Int = 96,
        metaGroupIndexWidth: Int = 16,
        streamAddrWidth: Int = 32,
        groupBitOffsetWidth: Int = 24,
        useSingleCycleLoop: Boolean = false
    ): GRDecoderCoreParams = {

        val outputSramAddrWidth = log2Ceil(groupSize) // e.g., 9
        val groupCountWidth = log2Ceil(groupSize + 1) // e.g., 10
        val bufferValidBitsWidth = log2Ceil(internalBufferWidth + 1) // e.g., 8
        val streamFetchWidthBytes = streamFetchWidth / 8 // e.g., 8

        GRDecoderCoreParams(
          grDecoderConfig,
          groupSize,
          weightWidth,
          zpWidth,
          streamFetchWidth,
          internalBufferWidth,
          metaGroupIndexWidth,
          streamAddrWidth,
          outputSramAddrWidth,
          groupCountWidth,
          bufferValidBitsWidth,
          streamFetchWidthBytes,
          groupBitOffsetWidth,
          useSingleCycleLoop
        )
    }

    val default: GRDecoderCoreParams = apply()
}

class MetaData(val p: GRDecoderCoreParams) extends Bundle {
    val start_byte_addr = UInt(p.streamAddrWidth.W)
    val zero_point = UInt(p.zpWidth.W)
}

case class DecoderBankParams(
    coreParams: GRDecoderCoreParams,
    P: Int,
    metaSramDepth: Int,
    sharedCacheKBytes: Int,
    metaDataType: MetaData
)

object DecoderBankParams {
    def apply(
        coreParams: GRDecoderCoreParams = GRDecoderCoreParams.default,
        P: Int = 8,
        metaSramDepth: Int = 250000,
        sharedCacheKBytes: Int = 2
    ): DecoderBankParams = {
        DecoderBankParams(
          coreParams,
          P,
          metaSramDepth,
          sharedCacheKBytes,
          new MetaData(coreParams)
        )
    }

    val default: DecoderBankParams = apply()
}


case class SystolicArrayParams(
    N: Int,
    weightWidth: Int,

    totalWeights: Int, // N*N
    saReadAddrWidth: Int // log2Ceil(N*N)
)

object SystolicArrayParams {
    def apply(
        N: Int = 16,
        weightWidth: Int = 4
    ): SystolicArrayParams = {

        val totalWeights = N * N
        val saReadAddrWidth = log2Ceil(totalWeights) // 14 bits

        SystolicArrayParams(
          N,
          weightWidth,
          totalWeights,
          saReadAddrWidth
        )
    }
    val default: SystolicArrayParams = apply()
}

case class WeightSRAMParams(
    P: Int,
    groupSize: Int,
    weightWidth: Int,
    sramAddrWidth: Int,

    N: Int,
    totalWeights: Int,
    saReadAddrWidth: Int,

    numBanks: Int,
    bankDepth: Int,
    bankAddrWidth: Int // 11 bits (log2(2048))
)

object WeightSRAMParams {
    def apply(
        decoderParams: DecoderBankParams = DecoderBankParams.default,
        saParams: SystolicArrayParams = SystolicArrayParams.default
    ): WeightSRAMParams = {

        val groupSize = decoderParams.coreParams.groupSize
        val P = decoderParams.P

        val weightsPerWave = P * groupSize
        val weightsPerTile = saParams.N * saParams.N
        val weightsPerColumnTile = saParams.N * groupSize
        val rawTotal = math.max(
          weightsPerTile,
          math.max(weightsPerWave, weightsPerColumnTile)
        )
        val totalWeights =
            if (rawTotal % weightsPerWave == 0) rawTotal
            else ((rawTotal / weightsPerWave) + 1) * weightsPerWave

        assert(totalWeights % groupSize == 0, "The size of the SRAM must be an integer multiple of the Group")
        val numGroups = totalWeights / groupSize
        assert(numGroups % P == 0, "The size of the SRAM must be an integer multiple of the Parallel Decoding Waves")

        val bankDepth = totalWeights / P
        val bankAddrWidth = log2Ceil(bankDepth)

        val realSaReadAddrWidth = log2Ceil(totalWeights)

        WeightSRAMParams(
          P,
          groupSize,
          saParams.weightWidth,
          decoderParams.coreParams.outputSramAddrWidth,
          saParams.N,
          totalWeights,
          realSaReadAddrWidth,
          P,
          bankDepth,
          bankAddrWidth
        )
    }

    val default: WeightSRAMParams = apply()
}

// PE Unit
case class PEParams(
    actWidth: Int,
    weightWidth: Int,
    zpWidth: Int,
    scaleWidth: Int,
    accWidth: Int
)

object PEParams {
    def apply(
        actWidth: Int = 8,
        weightWidth: Int = 4,
        zpWidth: Int = 8,
        scaleWidth: Int = 16,
        accWidth: Int = 32
    ): PEParams = {
        new PEParams(actWidth, weightWidth, zpWidth, scaleWidth, accWidth)
    }

    val default: PEParams = apply()
}


case class MetaSRAMParams(
    P: Int, // DecoderBank Degree of parallelism
    N: Int, // Pulse array dimensions
    zpWidth: Int,
    scaleWidth: Int,

    addrWidth: Int // log2Ceil(N)
)

object MetaSRAMParams {
    def apply(
        decoderParams: DecoderBankParams = DecoderBankParams.default,
        saParams: SystolicArrayParams = SystolicArrayParams.default,
        peParams: PEParams = PEParams.default
    ): MetaSRAMParams = {
        MetaSRAMParams(
          P = decoderParams.P,
          N = saParams.N,
          zpWidth = peParams.zpWidth,
          scaleWidth = peParams.scaleWidth,
          addrWidth = log2Ceil(saParams.N)
        )
    }
    val default: MetaSRAMParams = apply()
}

