# Code Structure Description
The code is divided into two parts: the algorithm implementation and the hardware implementation.

## Algorithm
1. The instructions for setting up the environment are as follows:
```
uv venv --python 3.12
uv pip install -r ./requirements.txt
```
2. Perform offline compression
```
python ./compress_model.py

The output is as follows:

--- Parallel Compression Start (Detailed Stats) ---
Model: facebook/opt-125m | Workers: 8
Group Size: 512 | Fallback: 0.95
Keep NPZ Files: False
Loading model metadata...
Found 73 layers.
Submitting tasks...
Processing layers in parallel...
Compressing: 100%|██████████████████████████████████████████████████████████████████████| 73/73 [03:04<00:00,  2.53s/it]

GS=512 Summary (Automated Report):
================================================================================
--- Overall Model Compression Summary ---
================================================================================
Model: facebook/opt-125m
Group Size: 512
----------------------------------------
Original Quantized Size (Baseline):       60.06 MB
  - Raw 4-bit Weights:                  58.91 MB
  - Metadata (Scales + ZP):             1.15 MB
Original Avg Bits Per Weight:           4.0781 bits
----------------------------------------
Final Compressed Size Breakdown:
  - Compressed Weights Stream:          49.73 MB
  - Metadata Breakdown:                 2.07 MB
    * Scales (FP16/32):                 0.92 MB
    * Zero Points (INT8):               0.23 MB
    * Indices/Offsets (UINT32):         0.92 MB
----------------------------------------
Total Final Size on Disk:               51.80 MB
----------------------------------------
--- Final Performance Metrics ---
Overall Compression Ratio:              1.16x
  (Calculated as: Baseline_Size / Total_Final_Size)
Final Average Bits Per Weight:          3.5171 bits
================================================================================

Cleaning up .npz files (auto-clean enabled)...
Cleaning up 73 .npz files...
Done.
```

3. Offline analysis results
If you choose to save the compressed file, you can analyze it offline.
```
python  ./compress_model.py  --keep_npz
python  ./algo/result_analy.py

The output is as follows:

Found 73 .npz files. Starting comprehensive analysis on './experiments/facebook_opt-125m_gs512'...
Analyzing Layers: 100%|█████████████████████████████████████████████████████| 73/73 [05:09<00:00,  4.24s/it]
============================================================
--- Overall Model Analysis Report ---
--- Analysis Target: ./experiments/facebook_opt-125m_gs512
============================================================

[Q0: Compression Performance ( Algorithm)]
Total Original Size (4-bit weights): 60,324.00 KB
----------------------------------------
  - Compressed Weights Size:         50,919.99 KB
  - Metadata Size (ZPs, Indices, Scales): 2,120.77 KB
Total Final Compressed Size:         53,040.75 KB
----------------------------------------
Overall Compression Ratio:           1.14x
Final Average Bits Per Weight:       3.52 bits

[Q1 & Q2: Group Encoding Type Breakdown]
Total Groups Analyzed: 241296
  - GR-Encoded Groups:   236218 (97.90%)
  - Fallback Groups:     5078 (2.10%)
  (Note: Fallback % is higher due to  'FALLBACK_SAVING_THRESHOLD=0.95')
  ......
```

## Hardware
The hardware portion of the code is built using Chisel, with the template based on https://github.com/chipsalliance/chisel-template. The environment setup also follows the instructions in the README file; this project uses sbt for testing.

Once you have set up the appropriate project environment, simply replace the "src/" directory in the project template with this project's "src/" directory and its files,

The hardware design described in the paper can be viewed in the code. In addition, we have verified the correctness of the code design through extensive testing. Once the environment is set up, you can run the following commands to test it:
```
sbt compile
sbt "testOnly gr_accelerator.decoder.DecodeUnitGRSpec"
...
```

Additionally, for simulation testing, you can export the corresponding Verilog code. The command is shown below:
```
sbt "runMain gr_accelerator.GenModules Top 4"
```
