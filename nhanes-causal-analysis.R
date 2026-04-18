rm(list = ls())
set.seed(123) 
# install.packages(c("haven", "dplyr", "tidyr", "ggplot2", "kableExtra", "marginaleffects"), quiet = TRUE)
library(haven)
library(dplyr)
library(tidyr)
library(ggplot2)
library(kableExtra)
library(marginaleffects)

provenance_log <- data.frame(
  step = character(),
  time = as.POSIXct(character()),
  description = character(),
  stringsAsFactors = FALSE
)

log_step <- function(desc) {
  provenance_log <<- rbind(provenance_log,
                           data.frame(step = nrow(provenance_log)+1,
                                      time = Sys.time(),
                                      description = desc))
}

log_step("شروع تحلیل - تنظیم seed")

demo <- read_xpt("DEMO_J.xpt")
bmx  <- read_xpt("BMX_J.xpt")
bpx  <- read_xpt("BPX_J.xpt")
log_step("داده های DEMO, BMX, BPX خوانده شد")


data_merged <- demo %>%
  inner_join(bmx, by = "SEQN") %>%
  inner_join(bpx, by = "SEQN")

data_clean <- data_merged %>%
  filter(RIDAGEYR >= 18) %>%
  select(SEQN, RIDAGEYR, RIAGENDR, BMXBMI, BPXSY1, BPXDI1) %>%
  mutate(
    age = RIDAGEYR,
    sex = factor(RIAGENDR, levels = c(1, 2), labels = c("Male", "Female")),
    bmi = BMXBMI,
    sbp = BPXSY1,
    dbp = BPXDI1,
    bmi_category = case_when(
      bmi < 18.5 ~ "Underweight",
      bmi < 25   ~ "Normal",
      bmi < 30   ~ "Overweight",
      TRUE       ~ "Obese"
    )
  ) %>%
  drop_na()

log_step("ادغام و نمونه نهایی")

cat("تعداد نمونه نهایی:", nrow(data_clean), "\n")
cat("تعداد مرد:", sum(data_clean$sex == "Male"),
    " | تعداد زن:", sum(data_clean$sex == "Female"), "\n")

model <- lm(sbp ~ bmi + age + sex, data = data_clean)
log_step("مدل رگرسیون خطی اجرا شد")

ate_marginal <- avg_slopes(model, variables = "bmi", vcov = "HC3")
log_step("g-computation با marginaleffects اجرا شد")

cat("\n=== نتیجه نهایی g-computation ===\n")
print(ate_marginal)

summary_stats <- data_clean %>%
  group_by(sex) %>%
  summarise(
    n = n(),
    Mean_Age = round(mean(age), 2),
    SD_Age   = round(sd(age), 2),
    Mean_BMI = round(mean(bmi), 2),
    SD_BMI   = round(sd(bmi), 2),
    Mean_SBP = round(mean(sbp), 2),
    SD_SBP   = round(sd(sbp), 2)
  ) %>%
  mutate(sex = ifelse(sex == "Male", "مرد", "زن"))

kbl(summary_stats, booktabs = TRUE, caption = "جدول ۱. خلاصه آمار توصیفی بر حسب جنس (NHANES 2017-2018)") %>%
  kable_styling(full_width = FALSE, latex_options = c("hold_position")) %>%
  save_kable("Table1_Descriptive.html")

log_step("جدول ۱ ذخیره شد")

ggplot(data_clean, aes(x = sex, y = bmi, fill = sex)) +
  geom_boxplot(alpha = 0.8, outlier.shape = 21, outlier.size = 2) +
  labs(title = "Figure 1. Distribution of BMI by Sex (NHANES 2017–2018)",
       x = "Sex", y = "Body Mass Index (kg/m²)") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none", plot.title = element_text(hjust = 0.5, face = "bold"))

ggsave("Figure1_BMI_by_Sex.png", width = 8, height = 6, dpi = 300)
log_step("نمودار Figure 1 ذخیره شد")

write.csv(provenance_log, "Provenance_Log.csv", row.names = FALSE)
cat("\n✅ Provenance_Log.csv ذخیره شد (ثبت کامل مراحل)\n")

cat("\n=== Session Info برای تکرارپذیری ===\n")
print(sessionInfo())

