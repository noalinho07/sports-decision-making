# =========================================================
# Stepwise linear mixed–models
# =========================================================

need <- c(
  "tidyverse","readr","forcats",
  "lme4","emmeans",
  "performance","parameters","broom.mixed","DHARMa"
)
to_install <- setdiff(need, rownames(installed.packages()))
if (length(to_install)) install.packages(to_install)
invisible(lapply(need, library, character.only = TRUE))

options(contrasts = c("contr.treatment","contr.poly"))

## 1) Daten  -----------------------------------------
base <- "/Users/noahjensen/Google Drive/MASTERARBEIT/Excel_for_R/cleaned"
rds_path <- file.path(base, "all_teams_OG_EF_clean_minimal.rds")
csv_path <- file.path(base, "all_teams_OG_EF_clean_minimal.csv")

df <- if (file.exists(rds_path)) readRDS(rds_path) else readr::read_csv(csv_path, show_col_types = FALSE)

# Referenzkategorien: Volleyball / Novices
df <- df %>%
  mutate(
    sport = fct_relevel(factor(sport), "Volleyball"),
    group = fct_relevel(factor(group), "Novices"),
    id    = factor(id),
    ttf   = as.integer(ttf) # 0/1
  )

## 2) Personlevel-EFs z-standardisieren -----------------------
first_non_na <- function(x) dplyr::first(na.omit(x))

df_person <- df %>%
  group_by(id, sport, group) %>%
  summarise(
    corsi_product_score = first_non_na(corsi_product_score),
    flankereffect       = first_non_na(flankereffect),
    nl_switchcost       = first_non_na(nl_switchcost),
    .groups = "drop"
  ) %>%
  mutate(
    z_corsi_product_score = as.numeric(scale(corsi_product_score)),
    z_flankereffect       = as.numeric(scale(flankereffect)),
    z_nl_switchcost       = as.numeric(scale(nl_switchcost))
  )

df_ml <- df %>%
  select(id, sport, group,
         evaluation_o1, mean_evaluation_alloptions, decision, number, ttf) %>%
  mutate(
    ttf_morethanoneoption = as.integer(number > 1 & ttf == 1) # optionales Zusatzkriterium
  ) %>%
  left_join(df_person, by = c("id","sport","group"))

## 3) ---------------------------------------------------

# --- AIC-Tabelle ---
aic_table <- function(...) {
  mods <- list(...)
  tibble(
    model = names(mods),
    AIC   = sapply(mods, AIC),
    BIC   = sapply(mods, BIC),
    logLik= sapply(mods, function(x) as.numeric(logLik(x)))
  ) %>%
    mutate(`ΔAIC` = AIC - min(AIC, na.rm = TRUE)) %>%
    arrange(AIC)
}

# --- Gaussian ML ---
fit_chain_gaussian <- function(data, y, ef_vars = c("z_corsi_product_score","z_flankereffect","z_nl_switchcost")) {
  d <- data %>% select(id, sport, group, all_of(y), all_of(ef_vars)) %>% drop_na() %>% droplevels()
  rhs_ef <- paste(ef_vars, collapse = " + ")
  f0 <- as.formula(paste0(y, " ~ 1 + (1|id)"))
  f1 <- as.formula(paste0(y, " ~ ", rhs_ef, " + (1|id)"))
  f2 <- as.formula(paste0(y, " ~ ", rhs_ef, " + sport + (1|id)"))
  f3 <- as.formula(paste0(y, " ~ ", rhs_ef, " + sport + group + (1|id)"))
  f4 <- as.formula(paste0(y, " ~ ", rhs_ef, " + sport*group + (1|id)"))
  
  m0 <- lmer(f0, data=d, REML=FALSE)
  m1 <- lmer(f1, data=d, REML=FALSE)
  m2 <- lmer(f2, data=d, REML=FALSE)
  m3 <- lmer(f3, data=d, REML=FALSE)
  m4 <- lmer(f4, data=d, REML=FALSE)  # Full (ML, für Vergleiche)
  
  list(
    lrt      = anova(m0, m1, m2, m3, m4, test="Chisq"),
    ic       = aic_table(Null=m0, `EF`=m1, `EF+Sport`=m2, `EF+Sport+Group`=m3, `EF+Sport×Group`=m4),
    full_REML= lmer(f4, data=d, REML=TRUE),  # Reporting
    data     = d
  )
}

# --- Binomial ML ---
fit_chain_binomial <- function(data, y, ef_vars = c("z_corsi_product_score","z_flankereffect","z_nl_switchcost")) {
  d <- data %>% select(id, sport, group, all_of(y), all_of(ef_vars)) %>% drop_na() %>% droplevels()
  rhs_ef <- paste(ef_vars, collapse = " + ")
  f0 <- as.formula(paste0(y, " ~ 1 + (1|id)"))
  f1 <- as.formula(paste0(y, " ~ ", rhs_ef, " + (1|id)"))
  f2 <- as.formula(paste0(y, " ~ ", rhs_ef, " + sport + (1|id)"))
  f3 <- as.formula(paste0(y, " ~ ", rhs_ef, " + sport + group + (1|id)"))
  f4 <- as.formula(paste0(y, " ~ ", rhs_ef, " + sport*group + (1|id)"))
  
  ctrl <- glmerControl(optimizer="bobyqa", optCtrl=list(maxfun=1e5))
  m0 <- glmer(f0, data=d, family=binomial, control=ctrl)
  m1 <- glmer(f1, data=d, family=binomial, control=ctrl)
  m2 <- glmer(f2, data=d, family=binomial, control=ctrl)
  m3 <- glmer(f3, data=d, family=binomial, control=ctrl)
  m4 <- glmer(f4, data=d, family=binomial, control=ctrl)  # Full (ML)
  
  list(
    lrt        = anova(m0, m1, m2, m3, m4, test="Chisq"),
    ic         = aic_table(Null=m0, `EF`=m1, `EF+Sport`=m2, `EF+Sport+Group`=m3, `EF+Sport×Group`=m4),
    full_model = m4, # Reporting (binomial hat kein REML)
    data       = d
  )
}

# ------------------------

report_block <- function(title, lrt, ic, model, is_binomial = FALSE) {
  cat("\n=================================================\n",
      title, "\n=================================================\n", sep = "")
  cat("\nLikelihood-ratio tests (verschachtelte ML-Modelle):\n"); print(lrt)
  cat("\nAIC/BIC/ΔAIC:\n"); print(ic)
  cat("\nParameter (95% CI):\n")
  if (is_binomial) {
    print(parameters::model_parameters(model, ci=.95))             # log-odds
    cat("\n…als Odds Ratios (95% CI):\n")
    print(parameters::model_parameters(model, ci=.95, exponentiate=TRUE))
  } else {
    print(parameters::model_parameters(model, ci=.95))
  }
  cat("\nModellgüte:\n"); print(performance::model_performance(model))
  cat("\nEstimated marginal means (sport × group):\n")
  print(emmeans(model, ~ sport*group, type = if (is_binomial) "response" else "link"))
  cat("\nTukey-Kontraste:\n"); print(pairs(emmeans(model, ~ sport*group), adjust="tukey"))
}

# --- (LMM vs. GLMM) ---
check_lmm <- function(model, label) {
  cat("\n--- Checks:", label, "(LMM) ---\n")
  print(performance::check_model(model))
}

check_glmm <- function(model, label) {
  cat("\n--- Checks:", label, "(GLMM binomial) ---\n")
  sim <- DHARMa::simulateResiduals(model)
  plot(sim)                             # Uniformität / Trends
  print(DHARMa::testDispersion(sim))    # Überdispersion
  print(DHARMa::testZeroInflation(sim)) # Zero inflation
  print(DHARMa::testUniformity(sim))    # KS-Test
}

## 4) Modelle pro AV ----------------------------------------------------

# 4.1 Qualität der ersten Option
res_o1 <- fit_chain_gaussian(df_ml, "evaluation_o1")
report_block("Qualität der ersten Option", res_o1$lrt, res_o1$ic, res_o1$full_REML, is_binomial = FALSE)
check_lmm(res_o1$full_REML, "evaluation_o1")

# 4.2 Mittelqualität aller Optionen
res_mean <- fit_chain_gaussian(df_ml, "mean_evaluation_alloptions")
report_block("Mittelqualität aller Optionen", res_mean$lrt, res_mean$ic, res_mean$full_REML, is_binomial = FALSE)
check_lmm(res_mean$full_REML, "mean_evaluation_alloptions")

# 4.3 Entscheidungsqualität
res_dec <- fit_chain_gaussian(df_ml, "decision")
report_block("Finale Entscheidungsqualität", res_dec$lrt, res_dec$ic, res_dec$full_REML, is_binomial = FALSE)
check_lmm(res_dec$full_REML, "decision")

# 4.4 Anzahl der Optionen
res_num <- fit_chain_gaussian(df_ml, "number")
report_block("Anzahl generierter Optionen", res_num$lrt, res_num$ic, res_num$full_REML, is_binomial = FALSE)
check_lmm(res_num$full_REML, "number")

# 4.5 TTF
res_ttf <- fit_chain_binomial(df_ml, "ttf")
report_block("TTF-Nutzung (0/1)", res_ttf$lrt, res_ttf$ic, res_ttf$full_model, is_binomial = TRUE)
check_glmm(res_ttf$full_model, "ttf")

# 4.6 TTF more than one option 
res_ttf_mo <- fit_chain_binomial(df_ml, "ttf_morethanoneoption")
report_block("TTF bei >1 Option (0/1)", res_ttf_mo$lrt, res_ttf_mo$ic, res_ttf_mo$full_model, is_binomial = TRUE)
check_glmm(res_ttf_mo$full_model, "ttf_morethanoneoption")

## 5) Modellvergleichstabelle alle AVs --------
compact_tables <- bind_rows(
  res_o1$ic      %>% mutate(Outcome = "Quality first option"),
  res_mean$ic    %>% mutate(Outcome = "Mean quality"),
  res_dec$ic     %>% mutate(Outcome = "Decision quality"),
  res_num$ic     %>% mutate(Outcome = "Number of options"),
  res_ttf$ic     %>% mutate(Outcome = "TTF (logit)")
) %>%
  relocate(Outcome) %>%
  arrange(Outcome, AIC)

print(compact_tables, n = Inf)
