# Group1
Group1Repository - Amber, Maeve, Shane, Maxine, Amanda

Team Agreement can be found [here](https://github.com/BIOL4110/Group1/blob/main/deliverables/TeamAgreement/TeamAgreement.md)

## Project Description
This project investigates the relationship between elevation and baseline glucocorticoid (GC) concentrations across several terrestrial mammalian species. Deriving data from HormoneBase, we explore whether baseline GC concentrations vary along an elevational gradient and consider how physiological responses and adaptations to high-altitude environmental conditions may affect these patterns.

Our study considers two competing hypotheses: 
1. Mammals at higher elevations will have higher baseline GC levels than those at lower elevations, due to physiological stress associated with hypoxia and changes in metabolic rate.
2. Mammals at higher elevations will have lower baseline GC levels than those at lower elevations, due to physiological adaptations to hypoxia and environmental stressors that allow them to maintain homeostasis.

## Data Source:
The data used for this study were obtained from the HormoneBase, a publicly available database compiling a collection of steroid hormone measurements from populations of free-living vertebrates.
Included in the database are measurements of gluccocorticoids, (i.e., cortisol and corticosterone) across five major vertebrate groups - fish, amphibians, birds, reptiles, and mammals.

The [HormoneBase Figshare repository](https://doi.org/10.6084/m9.figshare.5649727) has the original dataset available for download. 

The CC BY 4.0 licence applies to the associated publication: [licence](https://creativecommons.org/publicdomain/zero/1.0/)

[Vitousek, M. N., Johnson, M. A., Donald, J. W., Francis, C. D., Fuxjager, M. J., Goymann, W., Hau, M., Husak, J. F., Kircher, B. K., Knapp, R., Martin, L. B., Miller, E. T., Schoenle, L. A., Uehling, J. J., & Williams, T. D. (2018). HormoneBase, a population-level database of steroid hormone levels across vertebrates. Scientific Data, 5(1).] (https://doi.org/10.1038/sdata.2018.97)

## Data Selection 

For this study, records pertaining to baseline cortisol concentrations in terrestrial mammals were selected. Mammalian records with available female and male baseline cortisol concentrations and relative variables needed for our analysis were filtered from the dataset.

A sample-sized-weighted mean for each record was used to combine baseline cortisol readings for females and males. The final dataset consisted of 56 data points representing 12 mammalian species. 

## Statistical Analyses

The relationship between natural-log transformed baseline cortisol concentrations and elevation was investigated using a phylogenetic generalized linear mixed model (PGLMM). While species-level effects considered differences among species and shared evolutionary history, elevation was included as a fixed effect.

We generated a phylogenetic tree using the Open Tree of Life and the rotl package. Grafen's approach was used in the ape package to allocate branch lengths. The phyr package was used to integrate the generated phylogenetic tree into the PGLMM.

## DATA REPRODUCIBILITY

## Raw Data

Download the raw Hormonebase dataset from [HormoneBase Figshare repository](https://doi.org/10.6084/m9.figshare.5649727)

R scripts are located in the 'scripts' folder. 

**R Script Execution Order:**

1) 01_ScriptDataCleaning.R - Data cleaning and subsetting
2) 02_ScriptTreeCreation.R - Obtaining phylogeny for subsetted species
3) 03_ScriptModel.R - Phylogenetic generalized linear mixed model and outputs
4) 04_ScriptFigures.R - Main Figure generation

## R Packages to run Main Analysis:
The following R packages were used for data processing, visualization, and statistical analyses:
- **tidyverse** for data cleaning, visualization, and manipulation. 
- **fromhere** to locate the project directory and import the raw dataset.
- **dplyr** to filter, select, group, and summarize the mammalian dataset
- **rot1** corresponding species names, phylogenetic tree retrieval from Open Tree of Life.
- **ape** phylogenetic tree preparation and branch length allocation using Grafen's method.
- **phyr** PGLMM fitting

To run the exploratory scripts, additional packages used in preliminary analyses may be required. 

## Final Report

The Final Report can be found [here](https://github.com/BIOL4110/Group1/blob/main/deliverables/Final%20Report/FINAL%20PAPER_BIOL4110_GROUP1.docx)

