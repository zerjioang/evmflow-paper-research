# evmflow-paper-research

Files used in evmflow paper experiments

# 1000 contracts dataset output

Compressed dataset files of the nine evaluated SOTA tool is publicly available at: https://github.com/zerjioang/evmflow-dataset
Decompressing all this files locally will require between 20-30 GB of free space. Dataset includes full JSON trace with:

* input command details
* bytecode
* results
* error details if any
* scan results
* metrics collected during scan
* dot graphs
* svg files from .dot sources

# 100_000 contracts dataset output

See the content under ./100_000-sample-dataset

@
## Sample EVM CFG

See samples at ./sample-cfg

## Comparison analysis

Review comparison analysis data against 9 SOTA tools in ./comparison-analysis

## Path abortion analysis

Review detailed analysis data about our research of jump path abortion during the bytecode analisis under ./abort-analysis

## Additional experiments used during this reserach (unofficial)

* `extra-dataset-experiemental`: dataset of contract with dynamic jumps
* `ground-truth-evmlisa`: comparison with EVMlisa: Sound CFG generation