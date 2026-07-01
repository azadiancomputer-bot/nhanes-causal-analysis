
---
title: "Sensitivity Analysis of Regression Estimates in NHANES 2017–2018"
author: "Shima Azadian"
output:
  html_document:
    toc: true
    toc_depth: 3
    number_sections: true
    theme: readable
---

# Reproducibility Note

This file contains the complete analysis code.

Before running:
1. Download the following NHANES 2017–2018 files:
   - DEMO_J.xpt
   - BMX_J.xpt
   - BPX_J.xpt
2. Place them inside the folder `data/`.


```{r setup}
rm(list = ls())

library(tidyverse)
library(haven)
library(survey)
library(broom)
library(knitr)
```

# Path

```{r}
path <- "data"
```

# Load datasets

```{r}
demo <- read_xpt(file.path(path, "DEMO_J.XPT"))
bmx  <- read_xpt(file.path(path, "BMX_J.XPT"))
bpx  <- read_xpt(file.path(path, "BPX_J.XPT"))
```

# Merge datasets

```{r}
data <- demo %>%
  inner_join(bmx, by = "SEQN") %>%
  inner_join(bpx, by = "SEQN")

dim(data)
```

# Clean blood pressure variables

```{r}
bp_vars <- c("BPXSY1", "BPXSY2", "BPXSY3", "BPXSY4")

data <- data %>%
  mutate(
    across(
      all_of(bp_vars),
      ~ ifelse(.x >= 300, NA, .x)
    )
  )
```

# Create SBP scenarios

```{r}
data <- data %>%
  mutate(
    
    ##################################################
    # A1: first reading
    ##################################################
    
    SBP_A1 = BPXSY1,
    
    ##################################################
    # A2: mean of readings 1–3
    # at least 2 valid measurements required
    ##################################################
    
    n_A2 = rowSums(
      !is.na(select(., BPXSY1, BPXSY2, BPXSY3))
    ),
    
    SBP_A2 = ifelse(
      n_A2 >= 2,
      rowMeans(
        select(., BPXSY1, BPXSY2, BPXSY3),
        na.rm = TRUE
      ),
      NA
    ),
    
    ##################################################
    # A3: mean of readings 1–4
    # at least 2 valid measurements required
    ##################################################
    
    n_A3 = rowSums(
      !is.na(select(., BPXSY1, BPXSY2, BPXSY3, BPXSY4))
    ),
    
    SBP_A3 = ifelse(
      n_A3 >= 2,
      rowMeans(
        select(., BPXSY1, BPXSY2, BPXSY3, BPXSY4),
        na.rm = TRUE
      ),
      NA
    ),
    
    ##################################################
    # A4: mean of readings 2–4
    # at least 2 valid measurements required
    ##################################################
    
    n_A4 = rowSums(
      !is.na(select(., BPXSY2, BPXSY3, BPXSY4))
    ),
    
    SBP_A4 = ifelse(
      n_A4 >= 2,
      rowMeans(
        select(., BPXSY2, BPXSY3, BPXSY4),
        na.rm = TRUE
      ),
      NA
    )
  )
```

# Select variables

```{r}
analysis_data <- data %>%
  select(
    SEQN,
    SBP_A1,
    SBP_A2,
    SBP_A3,
    SBP_A4,
    BMXBMI,
    RIDAGEYR,
    RIAGENDR,
    RIDRETH3,
    DMDEDUC2,
    INDFMPIR,
    WTMEC2YR,
    SDMVPSU,
    SDMVSTRA
  ) %>%
  filter(RIDAGEYR >= 18) %>%
  mutate(
    RIAGENDR = factor(RIAGENDR),
    RIDRETH3 = factor(RIDRETH3),
    DMDEDUC2 = factor(DMDEDUC2)
  )

glimpse(analysis_data)

```

# Missing outcome summary

```{r}
missing_table <- tibble(
  Scenario = c("A1", "A2", "A3", "A4"),
  
  Missing_n = c(
    sum(is.na(analysis_data$SBP_A1)),
    sum(is.na(analysis_data$SBP_A2)),
    sum(is.na(analysis_data$SBP_A3)),
    sum(is.na(analysis_data$SBP_A4))
  )
) %>%
  mutate(
    Missing_percent =
      round(100 * Missing_n / nrow(analysis_data), 2)
  )

kable(missing_table)
```

# Create output folder

```{r}
dir.create("results", showWarnings = FALSE)
```

# Function to run models

```{r}
run_models <- function(data, sbp_var){
  
  ##################################################
  # Complete-case analysis
  ##################################################
  
  df <- data %>%
    select(all_of(c(
      sbp_var,
      "BMXBMI",
      "RIDAGEYR",
      "RIAGENDR",
      "RIDRETH3",
      "DMDEDUC2",
      "INDFMPIR",
      "WTMEC2YR",
      "SDMVPSU",
      "SDMVSTRA"
    ))) %>%
    rename(SBP = all_of(sbp_var)) %>%
    drop_na()
  
  ##################################################
  # B1: unweighted model
  ##################################################
  
  m1 <- lm(
    SBP ~ BMXBMI +
  RIDAGEYR +
  RIAGENDR +
  RIDRETH3 +
  DMDEDUC2 +
  INDFMPIR,

    data = df
  )
  
  r1 <- tidy(
    m1,
    conf.int = TRUE
  )
  
  ##################################################
  # B2: weighted least squares
  ##################################################
  
 ##################################################
# B2: survey model with weights only
##################################################

design_w <- svydesign(
  ids = ~1,
  weights = ~WTMEC2YR,
  data = df
)

m2 <- svyglm(
  SBP ~ BMXBMI +
    RIDAGEYR +
    RIAGENDR +
    RIDRETH3 +
    DMDEDUC2 +
    INDFMPIR,
  design = design_w
)

r2 <- tidy(m2) %>%
  mutate(
    conf.low  = estimate - qt(0.975, df = degf(design_w)) * std.error,
    conf.high = estimate + qt(0.975, df = degf(design_w)) * std.error,
    p.value   = 2 * pt(-abs(statistic), df = degf(design_w))
  )

  
  ##################################################
  # B3: survey-weighted model
  ##################################################
  
  design <- svydesign(
    ids = ~SDMVPSU,
    strata = ~SDMVSTRA,
    weights = ~WTMEC2YR,
    data = df,
    nest = TRUE
  )
  
 m3 <- svyglm(
  SBP ~ BMXBMI +
    RIDAGEYR +
    RIAGENDR +
    RIDRETH3 +
    DMDEDUC2 +
    INDFMPIR,
  design = design
)

  
r3 <- tidy(m3) %>%
  mutate(
    conf.low  = estimate - qt(0.975, df = degf(design)) * std.error,
    conf.high = estimate + qt(0.975, df = degf(design)) * std.error,
    p.value   = 2 * pt(-abs(statistic), df = degf(design))
  )



  
  ##################################################
  # Save results
  ##################################################
  
  write.csv(
    r1,
    paste0("results/", sbp_var, "_B1_unweighted.csv"),
    row.names = FALSE
  )
  
  write.csv(
    r2,
    paste0("results/", sbp_var, "_B2_weighted.csv"),
    row.names = FALSE
  )
  
  write.csv(
    r3,
    paste0("results/", sbp_var, "_B3_design.csv"),
    row.names = FALSE
  )
  
  return(
    list(
      B1 = r1,
      B2 = r2,
      B3 = r3,
      n = nrow(df)
    )
  )
}
```

# Run all SBP scenarios

```{r}
res_A1 <- run_models(analysis_data, "SBP_A1")
res_A2 <- run_models(analysis_data, "SBP_A2")
res_A3 <- run_models(analysis_data, "SBP_A3")
res_A4 <- run_models(analysis_data, "SBP_A4")
```

# Survey degrees of freedom

```{r}
design_all <- svydesign(
  ids = ~SDMVPSU,
  strata = ~SDMVSTRA,
  weights = ~WTMEC2YR,
  data = analysis_data,
  nest = TRUE
)

degf(design_all)
```

# Predicted SBP for visualization

```{r}
pred_data <- analysis_data %>%
  drop_na(
    SBP_A3,
    BMXBMI,
    RIDAGEYR,
    RIAGENDR,
    RIDRETH3,
    DMDEDUC2,
    INDFMPIR,
    WTMEC2YR,
    SDMVPSU,
    SDMVSTRA
  )

design_pred <- svydesign(
  ids = ~SDMVPSU,
  strata = ~SDMVSTRA,
  weights = ~WTMEC2YR,
  data = pred_data,
  nest = TRUE
)

model_pred <- svyglm(
  SBP_A3 ~ BMXBMI +
    RIDAGEYR +
    RIAGENDR +
    RIDRETH3 +
    DMDEDUC2 +
    INDFMPIR,
  design = design_pred
)


bmi_seq <- seq(
  min(pred_data$BMXBMI, na.rm = TRUE),
  max(pred_data$BMXBMI, na.rm = TRUE),
  length.out = 100
)

newdata <- data.frame(
  BMXBMI = bmi_seq,
  RIDAGEYR = mean(pred_data$RIDAGEYR, na.rm = TRUE),
  INDFMPIR = mean(pred_data$INDFMPIR, na.rm = TRUE)
)

newdata$RIAGENDR <- factor(
  levels(pred_data$RIAGENDR)[1],
  levels = levels(pred_data$RIAGENDR)
)

newdata$RIDRETH3 <- factor(
  levels(pred_data$RIDRETH3)[1],
  levels = levels(pred_data$RIDRETH3)
)

newdata$DMDEDUC2 <- factor(
  levels(pred_data$DMDEDUC2)[1],
  levels = levels(pred_data$DMDEDUC2)
)

newdata <- newdata[rep(1, length(bmi_seq)), ]
newdata$BMXBMI <- bmi_seq


fit <- predict(
  model_pred,
  newdata = newdata,
  type = "response"
)

pred_df <- data.frame(
  BMI = bmi_seq,
  SBP = as.numeric(fit)
)

write.csv(
  pred_df,
  "results/predicted_SBP_curve.csv",
  row.names = FALSE
)

head(pred_df)
```

# Plot predicted SBP curve

```{r fig.width=7, fig.height=5}
ggplot(pred_df, aes(x = BMI, y = SBP)) +
  geom_line(
    linewidth = 1.2,
    color = "steelblue"
  ) +
  labs(
    title = "Predicted Systolic Blood Pressure by BMI",
    x = "BMI",
    y = "Predicted SBP"
  ) +
  theme_minimal()
```

# Extract BMI coefficients

```{r}
extract_bmi <- function(result, sbp_name, model_name){
  
  result %>%
    filter(term == "BMXBMI") %>%
    mutate(
      SBP_Definition = sbp_name,
      Model = model_name
    ) %>%
    select(
      SBP_Definition,
      Model,
      estimate,
      std.error,
      conf.low,
      conf.high,
      statistic,
      p.value
    )
}

final_table <- bind_rows(
  
  extract_bmi(res_A1$B1, "A1", "B1"),
  extract_bmi(res_A1$B2, "A1", "B2"),
  extract_bmi(res_A1$B3, "A1", "B3"),
  
  extract_bmi(res_A2$B1, "A2", "B1"),
  extract_bmi(res_A2$B2, "A2", "B2"),
  extract_bmi(res_A2$B3, "A2", "B3"),
  
  extract_bmi(res_A3$B1, "A3", "B1"),
  extract_bmi(res_A3$B2, "A3", "B2"),
  extract_bmi(res_A3$B3, "A3", "B3"),
  
  extract_bmi(res_A4$B1, "A4", "B1"),
  extract_bmi(res_A4$B2, "A4", "B2"),
  extract_bmi(res_A4$B3, "A4", "B3")
)

kable(
  final_table,
  digits = 3,
  caption = "BMI coefficients across SBP definitions and analytic frameworks"
)
```

# Save final summary table

```{r}
write.csv(
  final_table,
  "results/final_BMI_summary_table.csv",
  row.names = FALSE
)
```

# End of report
```

