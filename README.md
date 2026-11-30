# What do tech job ads really ask for? Text clustering, skill networks and fuzzy role archetypes

An end-to-end analysis of **7,888 LinkedIn tech job postings**, entirely in **R**, with an interactive **Shiny dashboard**.
Course project for *Statistical Methods for Big Data Management* (Tor Vergata University, Rome).

**Dashboard:** _add the link here after publishing (Posit Connect Cloud)_

## Questions

1. Which role families exist in tech job ads when we cluster the **text** of the ad, not a hand-made list of skills?
2. Which skills travel together, and which skills **bridge** different role families?
3. How do role family and skills relate to **seniority** and **advertised pay**, and do individual skills add anything beyond the role?
4. Are the families sharp classes, or do many postings **blend** several of them?

## Data

*LinkedIn Job Postings (2023-2024)*, Kaggle (author: arshkon). The raw data is **not** included in this repository
(see the Kaggle page for the licence): download it and place `postings.csv`, `companies/`, `jobs/`, `mappings/`
in the project root.

Funnel: 123,849 postings -> 25,916 "tech" (LinkedIn IT tag or data/ML title) -> 24,038 after cleaning
(short/duplicate ads removed) -> 14,699 with at least one dictionary skill -> **7,888 with at least 2 core technical skills**.

## Methods

| Step | Script | What it does | Course topic |
|---|---|---|---|
| 1 | `R/01_explore.R` | structure, missing values, duplicates, scope | EDA |
| 2 | `R/02_clean_skills.R` | cleaning; 99-term skill dictionary (regex) -> binary skill matrix | preprocessing as a modelling decision |
| 3 | `R/03_text_cluster.R` | boilerplate removal, TF-IDF (uni+bigrams), LSA/SVD, spherical k-means, k selection, Ward comparison, bootstrap stability | text clustering, silhouette, ARI, cophenetic corr. |
| 4 | `R/04_skill_network.R` | skill co-occurrence network (Jaccard, lift), centrality, Louvain communities, threshold sensitivity | network analysis |
| 5 | `R/05_regression.R` | logistic regression (seniority), linear regression (log salary, robust SE), LASSO with 10-fold CV | regression, ML/Wald/LR tests, odds ratios, AIC, regularisation |
| 6 | `R/06_fuzzy_methods.R` | fuzzy c-means (PC, NPC, PE, Xie-Beni), CLARA, method comparison | fuzzy clustering, k-medoids |
| 7 | `R/07_prepare_app_data.R`, `app/app.R` | small result files and the Shiny dashboard | communication |

## Main findings

* **Nine role archetypes** appear in the text: ML/data science, data engineering, analytics/BI, DevOps/SRE, web/full-stack,
  sysadmin/network, IT project/testing, contract Java developers, and a large software-generalist group.
  Mean silhouette is only **0.064** and k-means vs Ward agree weakly (ARI 0.29): this is **soft structure**, not sharp classes.
  Bootstrap stability is reasonable (mean ARI 0.76; cluster Jaccard 0.64-0.89).
* **Fuzzy clustering** shows that about **49% of postings are hybrids** (highest membership below 0.5).
  Analytics/BI and data engineering are the crispest families; DevOps/SRE and IT project/testing the most diffuse.
* **Skill network** (64 skills, 268 edges, 5 communities, modularity 0.58): Python and machine learning are the main
  bridges (betweenness ~0.32); the ML skills form a clearly separate block.
* **Pay** (2,364 postings with a salary): relative to software generalists, ML/data science is about **+11%** and analytics/BI about **-20%**;
  senior postings about **+23%**; each stated year of experience about +3.5%. Out-of-sample R2 for log salary is 0.18 with role + controls,
  0.22 adding individual skills, 0.29 adding stated years and degree: **skills add a modest amount beyond the role**.
* **Seniority** is poorly predicted by role and skills (CV AUC 0.59 -> 0.62 with skills; 0.67 with stated years/degree).

### What did not work (kept on purpose)

1. Clustering 0/1 skill flags with Jaccard distance: silhouette ~0.04 (ads average ~2 skills, distances are mostly ties). -> cluster the text, describe with skills.
2. A recruiter's pasted intro sentence formed its own cluster with the **highest silhouette (0.39) but the lowest stability (Jaccard 0.23)**: high silhouette is not meaningful structure.
3. Project managers entered through generic skills (Excel, reporting). -> those no longer count towards the technical-skill filter.
4. Fuzzy c-means in the full 50-d space collapsed to memberships of exactly 1/9 (distance concentration). -> 10 dimensions and a small fuzzifier (m = 1.4).
5. Raw salary contains impossible values. -> keep 25k-600k USD, model log salary.

## Limitations

* Skills come from a keyword dictionary (recall-limited); ads are not a random sample of the labour market.
* Salary is shown in only ~30% of postings (selection); all regression results are **associations**, not causal effects.
* Seniority comes from LinkedIn's experience-level field, available for ~70% of the postings.

## Reproduce

```r
# R >= 4.4. Edit `proj` at the top of each script to your project folder, then run in order:
source("R/01_explore.R"); source("R/02_clean_skills.R"); source("R/03_text_cluster.R")
source("R/04_skill_network.R"); source("R/05_regression.R"); source("R/06_fuzzy_methods.R")
source("R/07_prepare_app_data.R")
shiny::runApp("app")
```

Packages: data.table, dplyr, stringr, quanteda, Matrix, irlba, cluster, mclust, e1071, igraph, glmnet, car, lmtest, sandwich,
ggplot2, shiny, bslib, plotly, visNetwork, DT. Seeds are fixed (`set.seed(2026)`). Intermediate `.rds` files are not versioned; the scripts regenerate them.

## Repository layout

```
R/        analysis scripts 01-07 (run in order)
app/      Shiny dashboard (app.R, data/, manifest.json)
outputs/  logs, result tables and figures (v1_* = first runs, kept to document design decisions)
```

## Author

Kuhyar Saeedi - MS student, Tor Vergata University of Rome.
