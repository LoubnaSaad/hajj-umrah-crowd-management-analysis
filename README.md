![Hajj and Umrah crowd management banner](assets/banner.svg)

[![Read the report](assets/btn-report.svg)](https://drive.google.com/file/d/1pmTBS8s4wH9l8wZMmno5s7wWEZ9PfAcI/view?usp=drive_link) [![Approach](assets/btn-approach.svg)](#approach) [![What the models show](assets/btn-models.svg)](#what-the-models-show) [![Run it](assets/btn-run.svg)](#run-it)

**During Hajj and Umrah, which crowd, weather and logistics conditions go with pilgrim fatigue, satisfaction and health, and how well can they be predicted?**

**Skills:** logistic regression, KNN classification, model evaluation (AIC, ROC), R

---

## Approach

![Workflow: exploration followed by three prediction tasks](assets/workflow.svg)

## Data

Public Kaggle dataset: [Hajj and Umrah Crowd Management](https://www.kaggle.com/datasets/ziya07/hajj-and-umrah-crowd-management-dataset), about 10,000 records and 30 variables in six groups.

![Dataset variables grouped into six themes](assets/data_map.svg)

## Prediction tasks

![The three prediction tasks](assets/tasks.svg)

## What the models show

**Fatigue (logistic regression).** Backward stepwise selection beat the full model with interactions. A simpler version without interaction terms gave almost the same AIC, so the interactions add little.

| Model | AIC (lower is better) |
|---|---:|
| Full model with all interactions | 9,091.4 |
| Backward stepwise | **8,956.3** |
| Without interaction terms | 8,957.5 |

The simplified model keeps six predictors: movement speed, weather, sound level, queue time, AR navigation success and crowd density. Three probability cut-offs were compared on the test set:

| Cut-off | Chosen by |
|---:|---|
| 0.27 | maximum accuracy |
| 0.29 | Youden index |
| 0.35 | maximum AUC |

**Honest takeaway:** the Hosmer-Lemeshow test rejects the fit and the AUC stays below 0.6, so fatigue is **hard to predict** from these variables. Weak discrimination is a valid finding: it tells decision makers that crowd density and weather alone do not explain pilgrim fatigue.

## Next steps

- Report accuracy, sensitivity and specificity for both KNN models
- Try tree-based models or a regularised logistic regression for fatigue
- Save the key plots automatically into `assets/`

## Run it

1. Download the Kaggle file and save it as `hajdataset.xlsx` next to the script.
2. Open `hajj_crowd_analysis.R` in RStudio and run it top to bottom.

<details>
<summary><b>R packages</b> (click to expand)</summary>

```r
install.packages(c("ggplot2","DescTools","dplyr","GGally","gridExtra","plotROC","caTools","class",
                   "caret","psych","readxl","MASS","ordinal","car","ResourceSelection","vcd",
                   "pROC","cutpointr","pscl"))
```

</details>

**Author:** Loubna Saad · [GitHub](https://github.com/LoubnaSaad) · [LinkedIn](https://linkedin.com/in/loubna-saad-b9bba4279)
