# Group1
Group1Repository - Amber, Maeve, Shane, Maxine, Amanda

Team Agreement can be found [here](https://github.com/BIOL4110/Group1/blob/main/TeamAgreement.md)

## Data Reproducibility

## Data Source:
The data used for this study were obtained from the HormoneBase database, which is a compiled collection of steroid hormone measurements from populations of free-living vertebrates.
Included in the database are measurements of glucocorticoids (cortisol and corticosterone) in five major vertebrate groups - fish, amphibians, birds, reptiles, and mammals.

The selection of studies for HormoneBase was based on criteria such as quantifying plasma hormone concentrations, selecting free-living adult populations, and measurements in standardized units (ng/mL).
The full publication has further details about data collection, research selection, and standardization.

## Citation:
[Vitousek, M. N., Johnson, M. A., Donald, J. W., Francis, C. D., Fuxjager, M. J., Goymann, W., Hau, M., Husak, J. F., Kircher, B. K., Knapp, R., Martin, L. B., Miller, E. T., Schoenle, L. A., Uehling, J. J., & Williams, T. D. (2018). HormoneBase, a population-level database of steroid hormone levels across vertebrates. Scientific Data, 5(1).] (https://doi.org/10.1038/sdata.2018.97)

## Project Description
This project investigates the relationship between elevation and baseline glucocorticoid (GC) concentrations across several terrestrial mammalian species. Deriving data from HormoneBase, we explore whether baseline GC concentrations vary along an elevational gradient and examine how physiological responses and adaptations to high-altitude environmental conditions may impact these patterns.

Our study considers two hypotheses: 
1. Mammals at higher elevations will have higher baseline GC levels than those at lower elevations, due to physiological stress associated with hypoxia and changes in metabolic rate.
2. Mammals at higher elevations will have lower baseline GC levels than those at lower elevations, due to physiological adaptations to hypoxia and environmental stressors that allow them to maintain homeostasis.

## R Packages
The following R packages were used for data processing, visualization, and statistical analyses:
- **fromhere:** to locate the project directory and import the raw dataset.
- **dplyr:** to filter, select, group, and summarize the mammalian dataset.
- **ggplot2:** to visualize the elevation and baseline cortisol concentrations relationship.
- **WebPower:** to conduct a statistical power analysis for linear regression.
- **broom:** for 
# To be added: phyr, lme4, ape, rotl, patchwork, DHARMa

#To be removed: broom, webpowerthe organizing and extraction of results from the linear regression model.





