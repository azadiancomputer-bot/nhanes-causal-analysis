#install.packages(c("haven", "dplyr", "tidyr", "knitr", "kableExtra", "ggplot2"), quiet = TRUE)
library(haven)
library(dplyr)
library(tidyr)
library(knitr)
library(kableExtra)
library(ggplot2)
demo <- read_xpt("DEMO_J.xpt")   # دموگرافیک
bmx  <- read_xpt("BMX_J.xpt")    # BMI و اندازه بدن
bpx  <- read_xpt("BPX_J.xpt")    # فشار خون
data_merged <- demo %>%
  inner_join(bmx, by = "SEQN") %>%
  inner_join(bpx, by = "SEQN")
data_clean <- data_merged %>%
  filter(RIDAGEYR >= 18) %>%                     
  select(SEQN, RIDAGEYR, RIAGENDR, BMXBMI, BPXSY1, BPXDI1) %>%
  mutate(
    age = RIDAGEYR,
    sex = factor(RIAGENDR, levels = c(1,2), labels = c("Male", "Female")),
    bmi = BMXBMI,
    sbp = BPXSY1,     # systolic blood pressure
    dbp = BPXDI1,     # diastolic
    bmi_category = case_when(
      bmi < 18.5 ~ "Underweight",
      bmi < 25   ~ "Normal",
      bmi < 30   ~ "Overweight",
      TRUE       ~ "Obese"
    )
  ) %>%
  drop_na()
print(paste("تعداد نمونه بعد از پاک:", nrow(data_clean)))
summary(data_clean[, c("age", "bmi", "sbp")])
table1 <- data_clean %>%
  group_by(sex) %>%
  summarise(
    n = n(),
    mean_age = mean(age, na.rm = TRUE),
    sd_age = sd(age, na.rm = TRUE),
    mean_bmi = mean(bmi, na.rm = TRUE),
    sd_bmi = sd(bmi, na.rm = TRUE),
    mean_sbp = mean(sbp, na.rm = TRUE),
    sd_sbp = sd(sbp, na.rm = TRUE)
  )

kable(table1, digits = 2, caption = "خلاصه آمار توصیفی داده‌ های NHANES ۲۰۱۷-۲۰۱۸") %>%
  kable_styling(full_width = FALSE)
writeLines(kable(table1, format = "latex", booktabs = TRUE, digits = 2), "table1.tex")

ggplot(data_clean, aes(x = sex, y = bmi, fill = sex)) +
  geom_boxplot(alpha = 0.8) +
  labs(title = "BMI Distribution by Sex (NHANES 2017-2018)", 
       y = "Body Mass Index (BMI)", 
       x = "Sex") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none")

ggsave("figure1_bmi.png", width = 6, height = 4, dpi = 300)
print("شکل با موفقیت ذخیره شد: figure1_bmi.png")

