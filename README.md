# Airplane Price Statistical Modelling

Statistical modelling of an airplane price dataset in R: exploratory analysis,
linear regression with diagnostics and transformations, model selection, and
principal component analysis.

## Questions

| Script | Focus |
|---|---|
| `Q1.R` | exploratory data analysis: distributions, group comparisons, categorical breakdowns |
| `Q2.R` | simple linear models, normality and residual diagnostics, variable transformations, interactions |
| `Q3.R` | multiple regression and model selection, residual/influence diagnostics, train/test prediction |
| `Q4.R` | principal component analysis: scores, loadings, variance explained |

## Repository layout

```
code/      R scripts (Q1-Q4) and the dataset
figures/   all generated plots (EDA, diagnostics, predictions, PCA)
report/    final report (PDF)
```

## Run

```bash
cd code
Rscript Q1.R
Rscript Q2.R
Rscript Q3.R
Rscript Q4.R
```

Each script reads `airplane_price_dataset.csv` and writes its figures to a
`figures_qN/` folder. Required packages: `lmtest`, `car`.

Homework 1, Statistical Modelling and Design of Experiments (SMDE), Master in Innovation and Research in Informatics, FIB UPC.
