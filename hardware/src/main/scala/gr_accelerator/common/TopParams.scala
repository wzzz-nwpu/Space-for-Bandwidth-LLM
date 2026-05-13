package gr_accelerator.common

import chisel3._
import chisel3.util._

case class TopAcceleratorParams(
    P: Int,
    N: Int,
    groupSize: Int,
    maxTiles: Int,

    decoderParams: DecoderBankParams,
    saParams: SystolicArrayParams,
    peParams: PEParams,
    weightSramParams: WeightSRAMParams,
    metaSramParams: MetaSRAMParams
)

object TopAcceleratorParams {
    def apply(
        P: Int = 8,
        N: Int = 16,
        groupSize: Int = 512
    ): TopAcceleratorParams = {

        val maxTiles = 1024

        require(
          N % P == 0,
          s"The dimension of the pulsed array, N($N), must be an integer multiple of the decoder’s parallelism, P($P); otherwise, WeightLoader will be unable to divide it evenly."
        )

        val peParams = PEParams.default
        val saParams =
            SystolicArrayParams(N = N, weightWidth = peParams.weightWidth)

        val coreParams = GRDecoderCoreParams.default.copy(groupSize = groupSize)
        val decoderParams = DecoderBankParams(
          coreParams = coreParams,
          P = P
        )

        val weightSramParams = WeightSRAMParams(decoderParams, saParams)
        val metaSramParams = MetaSRAMParams(decoderParams, saParams, peParams)

        new TopAcceleratorParams(
          P,
          N,
          groupSize,
          maxTiles,
          decoderParams,
          saParams,
          peParams,
          weightSramParams,
          metaSramParams
        )
    }

    val default: TopAcceleratorParams = apply(P = 8, N = 16, groupSize = 512)
}
