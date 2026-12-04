# ==============================================================================
# PROGETTO: People & HR Analytics - Attrition & Pay Equity
# SCRIPT:   hr_attrition_pay_equity.R
# OBIETTIVO: Pipeline completa (Data Audit, Cleaning, Feature Engineering,
#            Modelli Econometrici, Simulazione Monte Carlo, Grafici e Verifica)
# FONTE:    IBM HR Analytics Employee Attrition & Performance (Kaggle)
# ==============================================================================

library(dplyr)
library(tidyr)
library(readr)
library(ggplot2)
library(broom)
library(car)
library(scales)

# 0. CONFIGURAZIONE DIRECTORY E TEMA GRAFICO -----------------------------------
if (!dir.exists("output/charts")) dir.create("output/charts", recursive = TRUE)

theme_linkedin <- theme_minimal(base_size = 13) +
  theme(
    plot.title.position   = "plot",
    plot.caption.position = "plot",
    plot.subtitle         = element_text(size = 11.5, face = "bold", color = "#1B263B", margin = margin(b = 12)),
    plot.caption          = element_text(size = 9, color = "#4A5568", margin = margin(t = 12)),
    panel.grid.minor      = element_blank(),
    axis.title            = element_text(face = "bold", size = 11, color = "#1B263B"),
    legend.position       = "top"
  )

# ==============================================================================
# FASE 01: DATA QUALITY AUDIT, CLEANING & HR FEATURE ENGINEERING
# ==============================================================================
raw_hr <- read_csv("output/WA_Fn-UseC_-HR-Employee-Attrition.csv", show_col_types = FALSE)

# 1.1 Controlli di integrità (missing, duplicati, varianza zero, coerenza)
n_missing_vars <- raw_hr %>%
  summarise(across(everything(), ~ sum(is.na(.)))) %>%
  pivot_longer(everything(), names_to = "variabile", values_to = "n_missing") %>%
  filter(n_missing > 0) %>%
  nrow()

n_duplicati  <- sum(duplicated(raw_hr))
n_id_univoci <- n_distinct(raw_hr$EmployeeNumber)

constant_cols <- raw_hr %>%
  summarise(across(everything(), n_distinct)) %>%
  pivot_longer(everything(), names_to = "variabile", values_to = "n_valori_unici") %>%
  filter(n_valori_unici <= 1) %>%
  pull(variabile)

anomalie_logiche <- raw_hr %>%
  filter(
    YearsAtCompany > TotalWorkingYears |
      YearsInCurrentRole > YearsAtCompany |
      YearsSinceLastPromotion > YearsAtCompany |
      MonthlyIncome <= 0 |
      Age < 18
  )

cat("\n=== FASE 01: DATA QUALITY AUDIT ===\n")
cat("Dimensioni grezze            :", nrow(raw_hr), "righe x", ncol(raw_hr), "colonne\n")
cat("Variabili con missing (NA)   :", n_missing_vars, "\n")
cat("Righe duplicate / ID univoci :", n_duplicati, "/", n_id_univoci, "\n")
cat("Colonne costanti rimosse     :", paste(constant_cols, collapse = ", "), "\n")
cat("Incoerenze logiche rilevate  :", nrow(anomalie_logiche), "\n")

# 1.2 Pulizia e costruzione metriche HR (Compa-Ratio, RAL, stagnazione)
hr_data <- raw_hr %>%
  select(-all_of(constant_cols)) %>%
  mutate(
    attrition_flag = if_else(Attrition == "Yes", 1L, 0L),
    overtime_flag  = if_else(OverTime == "Yes", 1L, 0L),
    annual_income  = MonthlyIncome * 12,
    est_replacement_cost = annual_income * 0.75,
    promotion_stagnation_ratio = round(YearsSinceLastPromotion / (YearsAtCompany + 1), 3),
    education_label = factor(
      Education,
      levels = 1:5,
      labels = c("Below College", "College", "Bachelor", "Master", "Doctor"),
      ordered = TRUE
    ),
    job_satisfaction_label = factor(
      JobSatisfaction,
      levels = 1:4,
      labels = c("Low", "Medium", "High", "Very High"),
      ordered = TRUE
    ),
    work_life_balance_label = factor(
      WorkLifeBalance,
      levels = 1:4,
      labels = c("Bad", "Good", "Better", "Best"),
      ordered = TRUE
    ),
    tenure_band = case_when(
      YearsAtCompany < 2   ~ "0-1 anni (Neoassunti)",
      YearsAtCompany <= 5  ~ "2-5 anni",
      YearsAtCompany <= 10 ~ "6-10 anni",
      TRUE                 ~ "Oltre 10 anni"
    )
  ) %>%
  group_by(JobRole, JobLevel) %>%
  mutate(
    peer_group_size   = n(),
    peer_avg_income   = mean(MonthlyIncome, na.rm = TRUE),
    compa_ratio       = round(MonthlyIncome / peer_avg_income, 3),
    salary_percentile = if_else(peer_group_size == 1, 0.5, round(percent_rank(MonthlyIncome), 3))
  ) %>%
  ungroup() %>%
  mutate(
    pay_equity_band = case_when(
      compa_ratio < 0.90  ~ "Sotto-retribuito (<90%)",
      compa_ratio <= 1.10 ~ "In linea (90%-110%)",
      TRUE                ~ "Sopra-retribuito (>110%)"
    ),
    Department    = factor(Department),
    JobRole       = factor(JobRole),
    Gender        = factor(Gender),
    MaritalStatus = factor(MaritalStatus),
    JobLevel      = factor(JobLevel)
  )

write_csv(hr_data, "output/hr_processed_data.csv")

# ==============================================================================
# FASE 02: MODELLO 1 - DRIVER DI TURNOVER (LOGISTIC REGRESSION & DIAGNOSTICA)
# ==============================================================================
logit_attrition <- glm(
  attrition_flag ~ overtime_flag + compa_ratio + JobSatisfaction +
    EnvironmentSatisfaction + WorkLifeBalance + DistanceFromHome +
    YearsAtCompany + YearsSinceLastPromotion + JobLevel + MaritalStatus,
  data   = hr_data,
  family = binomial(link = "logit")
)

lrt_pval <- pchisq(
  logit_attrition$null.deviance - logit_attrition$deviance,
  df         = logit_attrition$df.null - logit_attrition$df.residual,
  lower.tail = FALSE
)
mcfadden_r2 <- 1 - (logit_attrition$deviance / logit_attrition$null.deviance)
prob_base   <- predict(logit_attrition, type = "response")
brier_score <- mean((hr_data$attrition_flag - prob_base)^2)

pos_preds <- prob_base[hr_data$attrition_flag == 1]
neg_preds <- prob_base[hr_data$attrition_flag == 0]
auc_roc   <- mean(outer(pos_preds, neg_preds, ">")) + 0.5 * mean(outer(pos_preds, neg_preds, "=="))

cat("\n=== FASE 02: DIAGNOSTICA MODELLO TURNOVER (GLM BINOMIALE) ===\n")
cat("LRT p-value vs modello nullo :", format.pval(lrt_pval, digits = 4), "\n")
cat("McFadden Pseudo-R2           :", round(mcfadden_r2, 4), "\n")
cat("Brier Score (calibrazione)   :", round(brier_score, 4), "\n")
cat("AUC-ROC (discriminazione)    :", round(auc_roc, 4), "\n")
cat("Max Cook's Distance          :", round(max(cooks.distance(logit_attrition)), 4), "\n\n")
print(vif(logit_attrition))

or_results <- tidy(logit_attrition, exponentiate = TRUE, conf.int = TRUE) %>%
  filter(term != "(Intercept)") %>%
  mutate(
    significativo = if_else(p.value < 0.05, "Significativo (p < 0.05)", "Non significativo"),
    term_label = case_when(
      term == "overtime_flag"           ~ "Straordinari (Sì vs No)",
      term == "compa_ratio"             ~ "Compa-Ratio (+1 unità)",
      term == "JobSatisfaction"         ~ "Soddisfazione Ruolo (1-4)",
      term == "EnvironmentSatisfaction" ~ "Soddisfazione Ambiente (1-4)",
      term == "WorkLifeBalance"         ~ "Work-Life Balance (1-4)",
      term == "DistanceFromHome"        ~ "Distanza Casa-Lavoro (km/mi)",
      term == "YearsAtCompany"          ~ "Anzianità Aziendale (anni)",
      term == "YearsSinceLastPromotion" ~ "Anni dall'Ultima Promozione",
      term == "MaritalStatusMarried"    ~ "Stato Civile: Sposato (vs Divorziato)",
      term == "MaritalStatusSingle"     ~ "Stato Civile: Single (vs Divorziato)",
      grepl("JobLevel", term)           ~ gsub("JobLevel", "Livello Gerarchico ", term),
      TRUE ~ term
    )
  )

# ==============================================================================
# FASE 03: MODELLO 2 - AUDIT EQUITÀ RETRIBUTIVA (OLS LOG-LINEARE & DIAGNOSTICA)
# ==============================================================================
lm_pay_equity <- lm(
  log(MonthlyIncome) ~ Gender + JobRole + JobLevel + TotalWorkingYears +
    YearsAtCompany + PerformanceRating + Education,
  data = hr_data
)

ncv_res     <- ncvTest(lm_pay_equity)
robust_vcov <- hccm(lm_pay_equity, type = "hc3")
beta_gender <- coef(lm_pay_equity)["GenderMale"]
se_robust   <- sqrt(diag(robust_vcov))["GenderMale"]
p_ols       <- summary(lm_pay_equity)$coefficients["GenderMale", "Pr(>|t|)"]
p_robust    <- 2 * pt(abs(beta_gender / se_robust), df = df.residual(lm_pay_equity), lower.tail = FALSE)

cat("\n=== FASE 03: DIAGNOSTICA MODELLO PAY EQUITY (OLS LOG-LINEARE) ===\n")
cat("Adjusted R-squared           :", round(summary(lm_pay_equity)$adj.r.squared, 4), "\n")
cat("Test Omoschedasticità p-value:", round(ncv_res$p, 4), "\n")
cat("Effetto GenderMale (beta)    :", round(beta_gender, 4), "\n")
cat("P-value standard OLS         :", round(p_ols, 4), "\n")
cat("P-value robusto (White HC3)  :", round(p_robust, 4), "\n\n")
print(vif(lm_pay_equity))

# ==============================================================================
# FASE 04: IMPATTO ECONOMICO E SIMULAZIONE WHAT-IF (MONTE CARLO)
# ==============================================================================
cost_by_dept <- hr_data %>%
  group_by(Department) %>%
  summarise(
    dipendenti     = n(),
    dimissioni     = sum(attrition_flag),
    tasso_turnover = mean(attrition_flag),
    costo_totale   = sum(est_replacement_cost[attrition_flag == 1]),
    .groups        = "drop"
  )

set.seed(123)
n_sim        <- 1000
overtime_idx <- which(hr_data$overtime_flag == 1)
n_cut        <- round(length(overtime_idx) * 0.30)

mc_savings <- replicate(n_sim, {
  df_tmp <- hr_data
  chosen <- sample(overtime_idx, size = n_cut)
  df_tmp$overtime_flag[chosen] <- 0L
  prob_new <- predict(logit_attrition, newdata = df_tmp, type = "response")
  sum((prob_base - prob_new) * df_tmp$est_replacement_cost)
})

mean_saving <- mean(mc_savings)

cat("\n=== FASE 04: SIMULAZIONE WHAT-IF (1.000 REPLICAZIONI MONTE CARLO) ===\n")
cat("Costo totale annuo turnover      :", dollar(sum(cost_by_dept$costo_totale), accuracy = 1), "\n")
cat("Risparmio medio (1.000 sim)      :", dollar(mean_saving, accuracy = 1), "\n")
cat("Intervallo 95% Monte Carlo       :", dollar(quantile(mc_savings, 0.025), accuracy = 1),
    "-", dollar(quantile(mc_savings, 0.975), accuracy = 1), "\n")
cat("Forbice prudenziale (50%-100% RAL):",
    dollar(mean_saving * (0.50 / 0.75), accuracy = 1), "-",
    dollar(mean_saving * (1.00 / 0.75), accuracy = 1), "\n")

# ==============================================================================
# FASE 05: ESPORTAZIONE GRAFICI AD ALTA RISOLUZIONE PER CAROSELLO LINKEDIN
# ==============================================================================
# Grafico 1: Forest Plot degli Odds Ratio
p1_forest <- ggplot(or_results, aes(x = estimate, y = reorder(term_label, estimate), color = significativo)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "#E63946", linewidth = 0.8) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high), height = 0.25, linewidth = 0.8) +
  geom_point(size = 3) +
  scale_color_manual(values = c("Significativo (p < 0.05)" = "#1D3557", "Non significativo" = "#A8DADC")) +
  labs(
    title    = NULL,
    subtitle = "Odds Ratio (IC 95%) stimati tramite regressione logistica multivariata (N = 1.470)",
    x        = "Odds Ratio (Valori > 1 aumentano la probabilità di uscita)",
    y        = NULL,
    color    = NULL,
    caption  = "Fonte: Elaborazione su IBM HR Analytics Dataset (Kaggle) | Linea tratteggiata = Nessun effetto (OR = 1)"
  ) +
  theme_linkedin

ggsave("output/charts/01_forest_plot_odds_ratio.png", p1_forest, width = 9, height = 5.6, dpi = 300)

# Grafico 2: Distribuzione del Compa-Ratio per Livello e Genere
pval_gender_str <- format(round(p_ols, 4), decimal.mark = ",")

p2_pay_equity <- ggplot(hr_data, aes(x = JobLevel, y = compa_ratio, fill = Gender)) +
  geom_hline(yintercept = c(0.90, 1.10), linetype = "dotted", color = "#457B9D", linewidth = 0.7) +
  geom_boxplot(alpha = 0.85, outlier.alpha = 0.4, width = 0.6) +
  scale_fill_manual(values = c("Female" = "#E76F51", "Male" = "#2A9D8F")) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  labs(
    title    = NULL,
    subtitle = "Distribuzione del Compa-Ratio (Salario / Media pari Ruolo e Livello) per genere",
    x        = "Livello Gerarchico (Job Level)",
    y        = "Compa-Ratio (%)",
    fill     = "Genere",
    caption  = paste0("Fonte: Elaborazione su IBM HR Analytics Dataset (Kaggle) | Test effetto genere: p = ", pval_gender_str, " (nessun gap significativo)")
  ) +
  theme_linkedin

ggsave("output/charts/02_pay_equity_comparatio.png", p2_pay_equity, width = 9, height = 5.2, dpi = 300)

# Grafico 3: Costo del Turnover per Dipartimento
mean_saving_str <- format(round(mean_saving), big.mark = ".", decimal.mark = ",")

p3_cost <- ggplot(cost_by_dept, aes(x = costo_totale, y = reorder(Department, costo_totale))) +
  geom_col(fill = "#1D3557", width = 0.55) +
  geom_text(
    aes(label = paste0(dollar(costo_totale, accuracy = 1), "\n(", percent(tasso_turnover, accuracy = 0.1), " turnover)")),
    hjust = -0.08, size = 3.6, fontface = "bold", color = "#1B263B", lineheight = 0.95
  ) +
  scale_x_continuous(
    labels = dollar_format(),
    expand = expansion(mult = c(0, 0.32))
  ) +
  coord_cartesian(clip = "off") +
  labs(
    title    = NULL,
    subtitle = "Costo annuo stimato del turnover volontario (ipotesi: 75% della RAL per uscita)",
    x        = "Costo Stimato di Sostituzione ($)",
    y        = NULL,
    caption  = paste0("Fonte: Elaborazione su IBM HR Analytics Dataset (Kaggle) | Simulazione Monte Carlo (1.000 iter.): -30% straordinari = ", mean_saving_str, "$ risparmiati")
  ) +
  theme_linkedin +
  theme(plot.margin = margin(t = 15, r = 35, b = 15, l = 15))

ggsave("output/charts/03_turnover_cost_dept.png", p3_cost, width = 10, height = 4.6, dpi = 300)

# ==============================================================================
# FASE 06: VERIFICA AUTOMATICA OUTPUT E RICONCILIAZIONE SLIDE LATEX
# ==============================================================================
results_log <- tibble(
  area      = character(),
  controllo = character(),
  atteso    = character(),
  rilevato  = character(),
  esito     = character()
)

add_check <- function(area, controllo, atteso, rilevato, condizione) {
  results_log <<- bind_rows(
    results_log,
    tibble(
      area      = area,
      controllo = controllo,
      atteso    = as.character(atteso),
      rilevato  = as.character(rilevato),
      esito     = if_else(isTRUE(condizione), "PASS", "FAIL")
    )
  )
}

# 6.1 File esportati
expected_files <- c(
  "output/hr_processed_data.csv",
  "output/charts/01_forest_plot_odds_ratio.png",
  "output/charts/02_pay_equity_comparatio.png",
  "output/charts/03_turnover_cost_dept.png"
)

for (f in expected_files) {
  exists_ok <- file.exists(f)
  size_kb   <- if (exists_ok) round(file.info(f)$size / 1024, 1) else 0
  add_check("File Output", basename(f), "Esistente (> 10 KB)", paste0(size_kb, " KB"), exists_ok && size_kb > 10)
}

# 6.2 Integrità CSV pulito
csv_data <- read_csv("output/hr_processed_data.csv", show_col_types = FALSE)

add_check("Dataset CSV", "Numero righe", "1470", nrow(csv_data), nrow(csv_data) == 1470)
add_check("Dataset CSV", "ID dipendenti univoci", "1470", n_distinct(csv_data$EmployeeNumber), n_distinct(csv_data$EmployeeNumber) == 1470)
add_check("Dataset CSV", "Valori mancanti (NA)", "0", sum(is.na(csv_data)), sum(is.na(csv_data)) == 0)
add_check("Dataset CSV", "Colonne costanti rimosse", "0 presenti",
          sum(c("EmployeeCount", "Over18", "StandardHours") %in% names(csv_data)),
          !any(c("EmployeeCount", "Over18", "StandardHours") %in% names(csv_data)))

peer_means <- csv_data %>%
  group_by(JobRole, JobLevel) %>%
  summarise(mean_cr = mean(compa_ratio), .groups = "drop")
max_cr_err <- max(abs(peer_means$mean_cr - 1))
add_check("Feature Eng.", "Media Compa-Ratio per gruppo di pari", "1.000 (tol. < 0.001)", round(max_cr_err, 5), max_cr_err < 0.001)

# 6.3 Riconciliazione numeri delle slide
or_overtime    <- round(exp(coef(logit_attrition)["overtime_flag"]), 2)
max_gvif_logit <- round(max(vif(logit_attrition)[, "GVIF^(1/(2*Df))"]), 3)
adj_r2_pay     <- round(summary(lm_pay_equity)$adj.r.squared, 2)
p_ols_gen      <- round(p_ols, 4)
p_hc3_gen      <- round(p_robust, 4)
share_rd_sales <- round(sum(cost_by_dept$costo_totale[cost_by_dept$Department %in% c("Research & Development", "Sales")]) / sum(cost_by_dept$costo_totale) * 100, 1)
sales_turnover <- round(cost_by_dept$tasso_turnover[cost_by_dept$Department == "Sales"] * 100, 1)
mc_mean        <- round(mean(mc_savings))
mc_low         <- round(quantile(mc_savings, 0.025) / 1e6, 2)
mc_high        <- round(quantile(mc_savings, 0.975) / 1e6, 2)

add_check("Slide 1-2", "Odds Ratio Straordinari", "5.18", or_overtime, or_overtime == 5.18)
add_check("Slide 2",   "Max GVIF corretto (Logit)", "< 2.000", max_gvif_logit, max_gvif_logit < 2.0)
add_check("Slide 3",   "Adjusted R2 Pay Equity", "0.89", adj_r2_pay, adj_r2_pay == 0.89)
add_check("Slide 3",   "P-value Gender (OLS standard)", "0.7028", p_ols_gen, p_ols_gen == 0.7028)
add_check("Slide 3",   "P-value Gender (White HC3)", "0.6968", p_hc3_gen, p_hc3_gen == 0.6968)
add_check("Slide 4",   "Quota costi R&D + Sales (%)", "96.1", share_rd_sales, share_rd_sales == 96.1)
add_check("Slide 4",   "Tasso turnover Sales (%)", "20.6", sales_turnover, sales_turnover == 20.6)
add_check("Slide 1-4", "Risparmio medio Monte Carlo ($)", "1192098", mc_mean, mc_mean == 1192098)
add_check("Slide 4",   "IC 95% Monte Carlo (M$)", "1.06 - 1.33", paste0(mc_low, " - ", mc_high), mc_low == 1.06 && mc_high == 1.33)

cat("\n====================================================================\n")
cat("FASE 06: REPORT DI VERIFICA OUTPUT E RICONCILIAZIONE SLIDE\n")
cat("====================================================================\n")
print(as.data.frame(results_log), row.names = FALSE)

n_fail <- sum(results_log$esito == "FAIL")
cat("\nTotale controlli:", nrow(results_log), "| Superati:", nrow(results_log) - n_fail, "| Falliti:", n_fail, "\n")

if (n_fail > 0) {
  stop("ATTENZIONE: Uno o più controlli non sono stati superati.")
} else {
  cat("TUTTI GLI OUTPUT SONO VERIFICATI E ALLINEATI AL CAROSELLO LATEX.\n")
}
