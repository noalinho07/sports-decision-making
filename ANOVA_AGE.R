# =========================================================
# 2 (Sport) × 2 (Expertise) – ANOVA
# =========================================================

## 0) Packages ------------------------------------------------
need <- c("tidyverse","readr","forcats","car","effectsize","emmeans","broom")
to_install <- setdiff(need, rownames(installed.packages()))
if (length(to_install)) install.packages(to_install)
invisible(lapply(need, library, character.only = TRUE))



## 1) Data ------------------------------------------
base     <- "/Users/noahjensen/Google Drive/MASTERARBEIT/Excel_for_R/cleaned"
rds_path <- file.path(base, "all_teams_OG_EF_clean_minimal.rds")
csv_path <- file.path(base, "all_teams_OG_EF_clean_minimal.csv")

df <- if (file.exists(rds_path)) readRDS(rds_path) else readr::read_csv(csv_path, show_col_types = FALSE)



## 2) Setup ----------------------------------
df_age <- df %>%
  filter(!is.na(age), !is.na(sport), !is.na(group)) %>%
  mutate(
    Sport     = fct_relevel(factor(sport), "Volleyball", "Ice Hockey"),
    Expertise = fct_relevel(factor(group), "Experts", "Novices")
  )



## 3) Descriptives -------------------------------
cat("\n===== Descriptives: Age =====\n")

desc_overall <- df_age %>%
  summarise(n = n(), M = mean(age), SD = sd(age), Median = median(age),
            Min = min(age), Max = max(age))
cat("\n-- Total --\n"); print(desc_overall)

desc_sport <- df_age %>%
  group_by(Sport) %>%
  summarise(n = n(), M = mean(age), SD = sd(age), Median = median(age),
            Min = min(age), Max = max(age), .groups = "drop")
cat("\n-- Sport --\n"); print(desc_sport)

desc_cells <- df_age %>%
  group_by(Sport, Expertise) %>%
  summarise(n = n(), M = mean(age), SD = sd(age), Median = median(age),
            Min = min(age), Max = max(age), .groups = "drop")
cat("\n-- Sport × Expertise --\n"); print(desc_cells)




## 4) 2×2-ANOVA (Type III) ---------------------------------
op <- options(contrasts = c("contr.sum","contr.poly"))

m  <- lm(age ~ Sport * Expertise, data = df_age)
a3 <- car::Anova(m, type = 3)

cat("\n===== Type-III-ANOVA: Age ~ Sport * Expertise =====\n")
print(a3)

## 5) Effect size (η²) ---------------------------
es <- effectsize::eta_squared(m, partial = TRUE)
cat("\n-- Eta Square --\n")
print(es)

## 6) EMMs & Post-hoc --------------------------
emm_cells <- emmeans::emmeans(m, ~ Sport * Expertise)
cat("\n-- Estimated Marginal Means --\n")
print(emm_cells)

cat("\n-- Tukey --\n")
print(pairs(emm_cells, adjust = "tukey"))

## 7)  -----------------
F_int   <- a3["Sport:Expertise", "F value"]
df1_int <- a3["Sport:Expertise", "Df"]
df2_int <- a3["Residuals",       "Df"]
p_int   <- a3["Sport:Expertise", "Pr(>F)"]
eta_int <- es |> dplyr::filter(Parameter == "Sport:Expertise") |> dplyr::pull(Eta2_partial)

cat(sprintf(
  "\nAPA: Interaction Sport × Expertise: F(%d, %d) = %.2f, p = %.3g, partial η² = %.2f\n",
  df1_int, df2_int, F_int, p_int, eta_int
))



## 8) Assumptions ------------------------------
cat("\n-- Assumptions --\n")
print(car::leveneTest(age ~ Sport * Expertise, data = df_age))   
cat("\nShapiro Test:\n")
print(shapiro.test(residuals(m)))                               
