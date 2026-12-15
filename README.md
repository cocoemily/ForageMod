# ForageMod

ForageMod is a simple agent-based model of foraging behaviors in an environment in which a burning event(either natural or forager-initiated) can temporarily improve local environmental productivity.

## ForageModv03

This is the most up-to-date NetLogo version of the ForageMod model. A full ODD description can be found on [OSF](https://osf.io/fmh3t/files/h5t6g).

The model can be run directly in NetLogo 7 using the built-in Interface or using BehaviorSpace. The model can also be run headless from the Command Line using the `.bat` files contained in this repository.

## Model Analysis

#### **data_processing_scripts**

Model analysis has two steps, beginning with processing the raw data using the `read-data.R` and `read-data_gridded-veg.R` files in the **/data_processing_scripts**. This folder also contains a secondary processing script, output-evolution-comparison.R, that should be run after reading the data with the aforementioned scripts. There are also two scripts for processing the data from the sensitivity analyses.

#### analysis_scripts

Once the raw data has been processed, all subsequent analysis scripts are in the **/analysis_scripts** folder. This includes four R scripts for creating figures 2 through 6 and an RMarkdown file with the supplementary analyses that make up Supplementary Material 3 (also available on OSF).

Note: the supplementary analyses can be run with a sampled dataset directly from this repository by uncommenting line 93 and commenting line 92 in `ForageModv03_Supplementary-Analyses.Rmd`. For reproducing the full results, the entire processed dataset for all modeled experiments is available on [OSF](https://osf.io/fmh3t/files/j6qf4).

This folder also contains the RMarkdown file used to do the sensitivity analyses presented in Supplementary Material 2 (also available on OSF).
