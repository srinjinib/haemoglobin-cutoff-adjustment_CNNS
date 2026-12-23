# Adjustment of Haemoglobin Cutoffs for Indian Children and Adolescents Using CNNS Data

## 1. Project Overview

Anaemia remains an important public health concern among children and adolescents in India. The identification of anaemia relies heavily on haemoglobin concentration thresholds, but the appropriateness of internationally recommended thresholds for specific populations remains an important area of investigation.

This project examines haemoglobin distributions among Indian children and adolescents aged 1–19 years using data from the **Comprehensive National Nutrition Survey (CNNS)**. It investigates the relationship between haemoglobin concentration and nutritional biomarkers and evaluates whether biomarker-based adjustments produce estimates that support population-specific haemoglobin cutoffs.

The analysis also examines how different approaches to missing biomarker observations influence the estimated lower tail of the haemoglobin distribution.

## 2. Research Objectives

The principal objectives were:

- To investigate the association between haemoglobin concentration and selected nutritional biomarkers across age and sex groups.
- To identify biomarkers exhibiting regression relationships with haemoglobin in the biologically expected direction.
- To develop an adjustment procedure accounting for biomarker deficiencies and incomplete observations.
- To estimate age- and sex-specific haemoglobin percentiles using the LMS method.
- To compare the estimated fifth percentiles with the haemoglobin cutoffs recommended by the World Health Organization (WHO) and those reported by Sachdev et al. (2021).
- To examine the influence of complete-case selection on estimated haemoglobin distributions.

## 3. Data Source

The analysis uses data from the **Comprehensive National Nutrition Survey (CNNS), 2016–18**, conducted in India.

The study population comprises children and adolescents aged 1–19 years, with analyses conducted separately for males and females.

The variables considered include:

| Category | Variables |
|---|---|
| Demographic | Age, sex |
| Primary outcome | Haemoglobin concentration |
| Nutritional biomarkers | Serum ferritin, folate, vitamin B12, vitamin A, zinc |
| Inflammatory marker | C-reactive protein (CRP) |
| Additional biomarkers | Cholesterol, HbA1c and creatinine, where applicable |

Biomarker reference thresholds were considered using the criteria reported by Sachdev et al. (2021).

Individual-level survey data are not included in this repository. The analysis relies on the original survey data, subject to applicable access and data-use conditions.

## 4. Statistical Methodology

The analysis was organised into several stages.

### 4.1 Biomarker Classification

Biomarker observations were evaluated against their respective reference thresholds. Individuals were classified according to whether their biomarker values fell within or outside the specified reference ranges.

Missing observations and values reported within ranges rather than as precise measurements were treated separately.

### 4.2 Regression Analysis

The association between haemoglobin concentration and individual biomarkers was examined through regression analysis.

Separate regression relationships were considered across six demographic strata:

- Males, aged 1–4 years
- Females, aged 1–4 years
- Males, aged 5–9 years
- Females, aged 5–9 years
- Males, aged 10–19 years
- Females, aged 10–19 years

The estimated regression coefficients were examined against the expected biological direction of association.

Biomarkers exhibiting coefficients in the expected direction were considered for haemoglobin adjustment. Biomarkers with coefficients in the opposite direction were not used for correction.

### 4.3 Biomarker-Based Haemoglobin Adjustment

An adjustment procedure was developed to account for biomarker observations that could influence the estimated lower tail of the haemoglobin distribution.

The procedure considered the observed biomarker values, reference thresholds, missing observations and cases where measurements were available only within specified ranges.

Adjustments were restricted to situations where the estimated biomarker–haemoglobin relationship supported the expected direction of correction.

### 4.4 Step 5: Primary Analytical Approach

The primary analysis included individuals with:

- No biomarker observations on the wrong side of their respective thresholds; or
- Exactly one biomarker observation on the wrong side of its threshold, with haemoglobin adjusted wherever the estimated relationship justified a correction.

Missing biomarker observations were not automatically classified as abnormal.

This approach retained a substantially larger sample while allowing for restricted biomarker-based adjustments.

### 4.5 Step 6: Complete-Case Approach

The analysis was repeated using only individuals with complete observations for haemoglobin and all biomarkers for which reference thresholds were available.

This provided a more restrictive comparison against the primary approach.

The complete-case analysis was used to examine how restricting the sample to individuals with fully observed biomarker profiles affected the estimated haemoglobin percentiles.

### 4.6 LMS Percentile Estimation

Age-specific haemoglobin distributions were estimated separately for males and females using the **LMS method** proposed by Cole and Green (1992).

The method models three age-dependent distributional parameters:

- **L (Lambda):** Skewness, represented through a Box–Cox transformation.
- **M (Mu):** Median of the distribution.
- **S (Sigma):** Coefficient of variation.

Smoothed percentile curves were obtained for:

- 5th percentile (P5)
- 25th percentile (P25)
- 50th percentile (P50)
- 75th percentile (P75)
- 95th percentile (P95)

The fifth percentile was particularly important because it represents the lower tail of the haemoglobin distribution and was used for comparison with existing diagnostic thresholds.

## 5. Key Findings

### 5.1 Biomarker Associations

The regression analysis indicated that the strength and direction of biomarker–haemoglobin associations varied across demographic groups.

Ferritin and vitamin A exhibited positive regression coefficients in all six strata. Folate showed coefficients opposite to the expected direction across all strata and was therefore excluded from the adjustment procedure.

Vitamin B12 and zinc generally showed associations in the expected direction, although exceptions were observed. CRP and several additional biomarkers also showed inconsistent relationships across age and sex groups.

### 5.2 Sample Retention

The complete-case approach retained only approximately 24–41% of the available observations, with the proportion declining across older age groups.

The Step 5 approach retained a substantially larger sample, generally around two to three times that of Step 6.

This difference is important because restricting the analysis to complete cases excludes a considerable proportion of the survey population.

### 5.3 Comparison with WHO Cutoffs

The estimated fifth percentile of haemoglobin remained below the WHO-recommended cutoff across all ages and both sexes under both analytical approaches.

The differences were particularly pronounced among younger children and adolescent girls.

### 5.4 Comparison with Sachdev et al. (2021)

The adjusted Step 5 estimates showed close agreement with the age- and sex-specific cutoffs reported by Sachdev et al. (2021).

For boys, the average difference between the estimated fifth percentile and the Sachdev et al. cutoff was approximately -0.05 g/dL, with larger differences at ages 1 and 2.

For girls, the fifth percentile was below the Sachdev et al. cutoff at 15 of the 19 ages, with differences observed throughout ages 12–19.

### 5.5 Preferred Analytical Approach

Step 5 was retained as the primary approach because it preserved a substantially larger sample while incorporating restricted biomarker-based adjustments.

Step 6 served as a comparative analysis, illustrating how complete-case selection can influence the estimated haemoglobin distribution.

Overall, the findings support the need to examine population-specific haemoglobin thresholds rather than relying exclusively on internationally established reference values.

## 6. Tools and Technologies

The analysis was conducted using **R**.

Statistical techniques and computational procedures included:

- Regression analysis
- Biomarker-based adjustment
- Missing-data handling
- Descriptive statistical analysis
- LMS percentile estimation
- Age- and sex-specific distributional comparisons
- Data visualisation

## 7. Repository Structure

```text
haemoglobin-cutoff-adjustment-cnns/
│
├── README.md
│
├── R Scripts/
│   ├── clean14.R
│   ├── clean59.R
|   ├── clean1019.R
│   ├── f14.R
│   ├── m14.R
│   ├── f59.R
│   ├── m59.R
│   ├── f1019.R
│   ├── m1019.R
|
└── Haemoglobin_Cutoff_Report.pdf
```

*The repository structure is indicative and may be updated as additional scripts and outputs are included.*

### Running the Scripts

The analysis is organised into two stages: data cleaning and final analysis.

**1. Data Cleaning**

The cleaning scripts prepare the datasets and objects required for the subsequent analysis.

- `clean14.R`: Data preparation for ages 1–4 years.
- `clean59.R`: Data preparation for ages 5–9 years.
- `clean1019.R`: Data preparation for ages 10–19 years.

Before running these scripts, set the working directory in RStudio to the project folder containing the required data files.

**2. Final Analysis**

After sourcing the appropriate cleaning script, run the corresponding final analysis scripts in the same RStudio session and working directory.

The final scripts are organised by age group and sex. For example:

- `m14.R`: Males aged 1–4 years.
- `f14.R`: Females aged 1–4 years.
- The remaining scripts follow the same naming convention for other age groups.

The final analysis scripts depend on the datasets and objects generated by the cleaning scripts. Therefore, the corresponding cleaning script must be sourced before running the final analysis scripts.

**Execution order:**

1. Set the working directory to the project folder.
2. Source `clean14.R` or `clean59.R` or `clean1019.R`, depending on the age group.
3. Source the corresponding final analysis scripts without changing the working directory or restarting the R session.
4. The scripts will perform the subsequent statistical analysis and percentile estimation.

## 8. Limitations

The findings should be interpreted in the context of the study design and analytical assumptions.

- Regression associations do not necessarily establish causal relationships between biomarkers and haemoglobin.
- Biomarker-based adjustments depend on the estimated direction and magnitude of the regression relationships.
- Complete-case selection may introduce selection bias when missingness is not random.
- The estimated percentiles depend on the sample composition and the assumptions underlying LMS smoothing.
- The analysis uses survey observations and reference thresholds that may not capture every source of variation in haemoglobin concentration.

The estimated fifth percentiles should therefore be interpreted as statistical estimates rather than independently validated clinical diagnostic thresholds.

## 9. References

1. Cole, T. J., & Green, P. J. (1992). Smoothing reference centile curves: The LMS method and penalized likelihood. *Statistics in Medicine, 11*(10), 1305–1319. https://doi.org/10.1002/sim.4780111005

2. Ministry of Health and Family Welfare, Government of India, UNICEF, & Population Council. (2019). *Comprehensive National Nutrition Survey (CNNS) national report.*

3. Sachdev, H. S., Porwal, A., Acharya, R., Ashraf, S., Ramesh, S., Khan, N., Kapil, U., Kurpad, A. V., & Sarna, A. (2021). Haemoglobin thresholds to define anaemia in a national sample of healthy children and adolescents aged 1–19 years in India: A population-based study. *The Lancet Global Health, 9*(6), e822–e831. https://doi.org/10.1016/S2214-109X(21)00077-2

4. World Health Organization. (2011). *Haemoglobin concentrations for the diagnosis of anaemia and assessment of severity.* WHO/NMH/NHD/MNM/11.1.

## 10. Acknowledgements

The author acknowledges the guidance received during the development of the research methodology and statistical analysis, as well as the original researchers responsible for the CNNS dataset and the published literature informing this investigation.
