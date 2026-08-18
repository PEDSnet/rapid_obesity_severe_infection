# Background: 

This is the repository for the PEDSnet HIRR project "Obesity and Risk of Serious Infection in Children and Adolescents: A PEDSnet Study". It contains the code and codesets that were used to generate the study cohorts and analytic datasets, run statistical analyses, and generate tables and figures for the manuscript.

The codes were run against the PEDSnet database version 6.2 using R version 4.5.2. 


**Senior PI:** Christopher Forrest

**Data Scientist:** Nhat Nguyen

**Project Manager:** Elana Dicocco

**Clinicians/Scientific Lead:** Amanda Nickle, Kenneth Walter McKinley

**Project Manager:** Elana Dicocco

## Code Organization

- [setup_argos.R](https://github.com/PEDSnet/rapid_obesity_severe_infection/blob/main/site/setup_argos.R) manages the database connection and loading the necessary files. Source this first. 
- [driver_covariates.R](https://github.com/PEDSnet/rapid_obesity_severe_infection/blob/main/code/driver_covariates.R) derives all independent and dependent covariates specified in the study DAP. 
- [driver_analytics_dataset.R](https://github.com/PEDSnet/rapid_obesity_severe_infection/blob/main/code/driver_analytics_dataset.R) builds the study cohort and generates the final analytic dataset. 
- [driver_cox_analysis_all_infections_Aim1.R](https://github.com/PEDSnet/rapid_obesity_severe_infection/blob/main/code/driver_cox_analysis_all_infections_Aim1.R) performs all statistical analyses, and generates tables and figures for Aim 1
- [driver_cox_analysis_by_infections_Aim2.R](https://github.com/PEDSnet/rapid_obesity_severe_infection/blob/main/code/driver_cox_analysis_by_infections_Aim2.R) performs all statistical analyses, and generates tables and figures for Aim 2
- [driver_Aim3.R](https://github.com/PEDSnet/rapid_obesity_severe_infection/blob/main/code/driver_Aim3.R) performs all statistical analyses, and generates tables and figures for Aim 3
- Functions used in the codes are located under the [/code](https://github.com/PEDSnet/rapid_obesity_severe_infection/tree/main/code) subdirectory with file names start with "cohort_". 
- Codesets used in the codes re located in the [/specs](https://github.com/PEDSnet/rapid_obesity_severe_infection/tree/main/specs) subdirectory.

## Report
- A report generating the tables and figures for the manuscript is generated in [rapid_report.qmd](https://github.com/PEDSnet/rapid_obesity_severe_infection/blob/main/reporting/rapid_report.qmd)

## Additional Notes
- All other files were used in preliminary/exploratory analyses and are not required to reproducing the study results.

- Tables used to compute the unscaled concurrent risk covariate (used in ACG DxPM quantile calculations) were generated using software implementing the ACG System (Version 13.0.1) licensed by Johns Hopkins University, and the code to generate them is not included in this repository.

