# School-Detectable Risk Profiles and Adolescent Self-Harm: Suicidal Thoughts and Preparation in the Context of Family Support


This repository contains the analysis code, figures, and supplementary tables for the study of 508 adolescents in Shanghai, China. The models adjust for age and sex. Family support is the mean of items 4 (sharing happy events with family) and 36 (seeking family help when facing difficulties). The main model uses four bullying profiles and the sensitivity analysis uses three.

## Figures and supplementary tables

[Download Figures 1 and 2 and Supplementary Tables S1–S9](output/Supplementary_Tables_and_Figures.zip)

- [Figure 1](output/Figure/Figure1_combined.pdf) shows item means and adjusted outcome means at age 15.33 years with the same sex distribution across profiles. Age slopes vary across internet and bullying profiles for suicidal thoughts and preparation and across bullying profiles for self-harm. The other three comparisons use a common age slope. Age is centered at the sample mean. Partial η² compares the full model with a model that omits the profile indicators and retains any age-by-profile interactions.
- [Figure 2](output/Figure/Figure_2.pdf) shows the pathways and their tests. [Panel C](output/Figure/figure_C_conditional_indirect.pdf) shows the sum of the three conditional indirect contrasts in each domain. Each pointwise 95% bias-corrected interval uses the sum calculated within each bootstrap sample.

The [supplementary workbook](output/supplementary_materials.xlsx) contains nine tables.

| Tables | Contents |
| --- | --- |
| S1–S3 | Profile fit and classification by domain |
| S4–S5 | Mediation and family support models with four or three bullying profiles |
| S6 | Comparison of two reference profiles for academic disengagement |
| S7 | Multinomial latent class analysis of categorical indicators |
| S8 | Bolck–Croon–Hagenaars (BCH) weighting for classification error |
| S9 | Sensitivity to measurement error in family support |

## Multiple testing

The Benjamini–Hochberg (BH) procedure controls the false discovery rate at 5% within each family of related outcome tests. The three sex comparisons, six ANCOVAs, seven main path tests, and seven interaction tests form separate families. The four-profile analysis includes nine relative indirect contrasts, 27 conditional indirect contrasts and nine high-minus-low contrasts, adjusted in separate families. Each model and bullying-profile solution is adjusted separately. Intervals are pointwise. The BLRT p values in S1–S3 are unadjusted model-selection diagnostics. The [profile-analysis script](code/STEP3_latent_profile_analysis.R) refits each comparison using the three simulated item scores and 999 valid parametric bootstrap samples (seed 2026). A dash indicates no smaller model or no increase in the fitted log likelihood. Class proportions include classes with zero most-likely assignments.

The [aggregate test results](output/BH_results.csv) for Tables 1, 2, S4 and S5 give each raw and adjusted p value, test family, and corresponding table row. To reproduce these adjustments from the published [aggregate inputs](code/revision/BH_inputs.csv), open the [analysis scripts folder](code/revision) in a terminal and run

```sh
Rscript --vanilla apply_BH.R
```

## Reproducing the figures and models

The figures use the aggregate plot inputs supplied with the repository. From the [analysis scripts folder](code/revision), run

```sh
python Figure1.py
python Figure2.py
```

These commands require NumPy, pandas, Matplotlib, and Arial. Figure 2 also uses XeLaTeX with TikZ and the standalone class. Both scripts accept `--data` and `--output` to select a different aggregate input or output PDF.

Researchers with authorized study files can reproduce the adjusted ANCOVAs and the four- and three-profile STEP4/STEP5 models using R. From the same folder, supply the private study directory and a directory for the aggregate results.

```sh
Rscript --vanilla run_models.R "/path/to/private-study" "/path/to/aggregate-results"
```

The private study directory supplies the five source files for STEP1 under `data/`, the four-profile LPA workspace under `github_upload/output/` or `output/`, and a three-profile workspace ending in `_3class.RData` under `敏感性分析/output/` or `output/`. The script writes `Figure1_values.json`, `Figure2_data.json`, `supplement_models.json`, `BH_results.csv` and `BH_reference_C1.csv` to the requested output directory. The last file gives the adjusted tests using low academic disengagement as the reference (S6). It derives the raw p values from the fitted models and screening comparisons before applying BH. It uses student-clustered HC1 Wald tests and 10,000 student-level bootstrap draws (seed 2026) for pointwise bias-corrected intervals. Tables S4 and S5 report both solutions side by side.

## Sensitivity analyses

Run the following command from the same folder with the authorized inputs and a separate output directory outside this repository.

```sh
Rscript --vanilla sensitivity/run_sensitivity.R "/path/to/private-study" "/path/to/sensitivity-results"
```

The [scripts](code/revision/sensitivity) fit one to five classes per domain and compare the BIC-selected and four-class solutions (S7). They reconstruct the four-profile classification probabilities, apply BCH weights and check the indirect estimates with 200,000 paired bootstrap draws (S8). The path models multiply the three domain-specific BCH weights. This assumes that assignment in each domain depends only on the underlying profile in that domain and that classification errors are independent given the three underlying profiles.

The method-of-moments analysis assumes family support reliabilities of .65, .73 and .85 (S9). Bootstrap intervals use only resamples for which the corrected cross-product matrices in both equations were positive definite and the Cholesky decompositions succeeded.

- `LCA_fit.csv`, `profile_means.csv`, `crosswalk.csv` and `classification.csv` describe model fit and assignments.
- For the six reported comparisons, use rows with `primary = TRUE` and the `primary_bh` column in `ANCOVA.csv`. Match these rows to `ANCOVA_means.csv` by model, domain, outcome and slope.
- `effects.csv`, `omnibus.csv` and `diagnostic.csv` give the estimates, joint tests and counts of usable fits. `precision200k.csv` gives the paired bootstrap check.

## R environment

The models were run in R 4.5.2. The scripts use tidyverse, readxl and jsonlite. The sensitivity analyses also require mclust (tested with 6.1.2). The project lockfile covers the original project dependencies. Make sure mclust is installed in a library available to Rscript. The scripts also check the private study directory for an existing renv library.

## Data Availability

Access to the raw data (emotion-sonar records, physical-fitness tests, and psychological assessments) and participant-level analysis files requires permission from the data rights holder and applicable ethics and data-governance approvals. The public figures and BH results can be reproduced using the aggregate files supplied here.

## Data preparation and analysis scripts

The STEP1–STEP3 scripts in `code/` prepare the data and estimate the latent profiles. STEP3 produces the model-fit diagnostics for Tables S1–S3. The standalone STEP4 and STEP5 scripts and their CSV outputs use a different model specification. To reproduce the models reported in the article, use `run_models.R` as shown above.

1. **STEP1_data_integration.R**: integrates the emotion-sonar, physical-fitness, Baoshan psychological assessment, and main psychological assessment data, and performs data cleaning (requires the restricted raw data);

2. **STEP2_demographic_differences.R**: examines demographic differences in suicidal thoughts and preparation and self-harm;

3. **STEP3_latent_profile_analysis.R**: estimates the latent profile models;

4. **STEP4_mediation_model.R**: the mediation model without moderation (reads `output/LPA_analysis_data.RData`);

5. **STEP5_moderated_mediation_model.R**: the two-stage moderated mediation model (reads `output/LPA_analysis_data.RData`).
