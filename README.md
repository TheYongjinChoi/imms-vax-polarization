# More Than Left and Right: How Political Polarization Shapes Caregiver Vaccine Confidence and MMR Vaccination Across 21 Countries

This repository contains the data analysis pipeline and replication code for the study examining the political polarization of caregiver vaccine confidence and MMR uptake across 21 countries. This research is conducted as part of the **Immunisation Metrics and Monitoring Studies (IMMS)** and coordinated by the Vaccine Confidence Project (VCP) team. The corresponding manuscript is prepared for submission to the *XXX (XXX)*.

---

## Manuscript information

### **Title**
**More Than Left and Right: How Political Polarization Shapes Caregiver Vaccine Confidence and MMR Vaccination Across 21 Countries**

### Citation: > Choi, Y., Fox, A., Larson, H. J., & de Figueiredo, A. (forthcoming). *More Than Left and Right: How Political Polarization Shapes Caregiver Vaccine Confidence and MMR Vaccination Across 21 Countries*.

### **Authors & Affiliations**
* **Yongjin Choi** $^1$
* **Ashley Fox** $^2$
* **Heidi J. Larson** $^{1,3,4}$
* **Alex de Figueiredo** $^1$

$^1$ *Department of Infectious Disease Epidemiology and Dynamics, London School of Hygiene and Tropical Medicine, London, United Kingdom* $^2$ *Department of Public Administration and Policy, University at Albany, State University of New York, NY, USA* $^3$ *Centre for the Evaluation of Vaccination, Vaccine & Infectious Disease Institute, University of Antwerp, Antwerp, Belgium* $^4$ *Department of Health Metrics Sciences, University of Washington, Seattle, WA, USA*

### **Funding**
This study was funded by the Gates Foundation.

---

## Study data

Data were drawn from the 2025 IMMS, coordinated by the VCP at the LSHTM. While the global IMMS wave spanned 23 countries, this analysis evaluates a subset of 21 countries that explicitly captured respondents' political orientation. The final sample included 39,874 child caregivers. Caregivers were defined as adults aged 18 years or older who identified as a parent or primary guardian of a child aged 17 years or younger residing in the same household. The standardized survey instrument measured vaccine confidence, childhood vaccine uptake, behavioural and social drivers of vaccination, media and information environments, misinformation exposure, institutional trust, and sociodemographic characteristics. Data collection and protocols were reviewed and approved by the LSHTM Ethics Committee (Reference: 31474).

---

## File descriptions

The core analysis is based on the multi-country dataset collected in 2025 ($N = 39,874$).

```text
The complete analytical pipeline is structured as follows:

```text
├── _master.qmd          # Master quarto script to organize and compile the entire analysis
├── 01_data_prep.R       # Data cleaning, recoding, and initial variable preparation (eSupplement 2)
├── 02_imputation.R      # Handling of missing data via multiple imputation procedures
├── 03_descriptive.R     # Descriptive statistics (Table 1)
├── 04_benchmark.R       # Benchmarking analysis and validation of political measures (eSupplement 5)
├── 05_reg_vci.R         # Subnational fixed-effects linear regression models for the Vaccine Confidence Index model (Figure 2, eSupplement 7)
├── 06_reg_mmr.R         # Logistic regression models for MMR vaccine uptake (Figure 3, eSupplement 9)
├── 07_density.R         # Density plots and visualisations of political orientation measures (eSupplement 8)
├── 08_dml.R             # Robustness checks using Double/Debiased Machine Learning (DML) (eSupplement 9)
├── initial.R            # Global configurations and package dependencies
└── vaxAgeReq_new.csv    # External reference dataset on country-specific vaccine age requirements
