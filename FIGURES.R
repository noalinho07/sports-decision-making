# =========================
# EF × Sport × Expertise – Barplots (Mean ± SE)
# =========================

need <- c("tidyverse")
to_install <- setdiff(need, rownames(installed.packages()))
if (length(to_install)) install.packages(to_install)
invisible(lapply(need, library, character.only = TRUE))

options(dplyr.summarise.inform = FALSE)

OUT_DIR <- file.path("~","Downloads")   # <- Zielordner für Export

# ---------- DATA ----------
base     <- "/Users/noahjensen/Google Drive/MASTERARBEIT/Excel_for_R/cleaned"
rds_path <- file.path(base, "all_teams_OG_EF_clean_minimal.rds")
csv_path <- file.path(base, "all_teams_OG_EF_clean_minimal.csv")

df_raw <- readr::read_csv(csv_path, show_col_types = FALSE)

# Factor-Levels setzen
df_raw <- df_raw %>%
  mutate(
    sport = sport %>% as.character() %>% stringr::str_trim(),
    sport = factor(sport, levels = c("Volleyball","Ice Hockey")),
    group = factor(group, levels = c("Experts","Novices"))
  )

message("CHECK raw counts:")
print(table(df_raw$sport, useNA = "ifany"))
print(dplyr::count(df_raw, sport, group))

# df_person
first_non_na <- function(x) dplyr::first(na.omit(x))
df_person <- df_raw %>%
  group_by(id, sport, group) %>%
  summarise(
    flankereffect       = first_non_na(flankereffect),
    nl_switchcost       = first_non_na(nl_switchcost),
    corsi_product_score = first_non_na(corsi_product_score),
    .groups = "drop"
  )

# Check:
message("CHECK df_person counts:")
print(dplyr::count(df_person, sport, group))

# ---------- HILFSFUNKTIONEN ----------
se <- function(x) sd(x, na.rm = TRUE) / sqrt(sum(!is.na(x)))

# Times New Roman
theme_apa <- function(base_size = 12, base_family = "Times New Roman"){
  theme_minimal(base_size = base_size, base_family = base_family) +
    theme(
      text              = element_text(family = base_family),
      panel.grid.major.x= element_blank(),
      panel.grid.minor  = element_blank(),
      axis.title.x      = element_blank(),
      legend.position   = "top",
      legend.title      = element_blank(),
      plot.title        = element_text(hjust = 0.5, face = "plain", margin = margin(b = 6))
    )
}

# Farben
col_experts <- "#0072B2"
col_novices <- "#E69F00" 

pdf_device <- "pdf"

theme_apa <- function(base_size = 12, base_family = "Times"){
  theme_minimal(base_size = base_size, base_family = base_family) +
    theme(
      text              = element_text(family = base_family),
      panel.grid.major.x= element_blank(),
      panel.grid.minor  = element_blank(),
      axis.title.x      = element_blank(),
      legend.position   = "top",
      legend.title      = element_blank(),
      plot.title        = element_text(hjust = 0.5, face = "plain", margin = margin(b = 6))
    )
}


group_means <- function(df_in, yvar){
  df_in %>%
    group_by(sport, group) %>%
    summarise(
      M  = mean({{ yvar }}, na.rm = TRUE),
      SE = se({{ yvar }}),
      n  = sum(!is.na({{ yvar }})),
      .groups = "drop"
    ) %>%
    arrange(sport, group)
}

diagnose_var <- function(df_in, yvar, var_name){
  cat("\n================ DIAG:", var_name, "================\n")
  print(group_means(df_in, {{ yvar }}))
  cat("=====================================================\n")
}

# Plotfunktion
make_barplot_se <- function(df_in, yvar, ylab, outfile,
                            title = NULL,
                            ylim = NULL, ybreaks = waiver(),
                            show_legend = TRUE,
                            width_in = 3.25, height_in = 2.6,
                            device_pdf = pdf_device,
                            out_dir = NULL) {
  
  target_dir <- if (is.null(out_dir)) OUT_DIR else out_dir
  if (!dir.exists(target_dir)) dir.create(target_dir, recursive = TRUE)
  
  sumdat <- df_in %>%
    group_by(sport, group) %>%
    summarise(
      M  = mean({{ yvar }}, na.rm = TRUE),
      SE = se({{ yvar }}),
      n  = sum(!is.na({{ yvar }})),
      .groups = "drop"
    )
  
  p <- ggplot(sumdat, aes(x = sport, y = M, fill = group)) +
    geom_col(position = position_dodge(width = 0.8), width = 0.7) +
    geom_errorbar(aes(ymin = M - SE, ymax = M + SE),
                  position = position_dodge(width = 0.8), width = 0.15) +
    scale_fill_manual(values = c("Experts" = col_experts, "Novices" = col_novices)) +
    labs(x = NULL, y = ylab, title = title) +
    theme_apa()
  
  if (!show_legend) {
    p <- p + theme(legend.position = "none")
  }
  
  if (!is.null(ylim) || !is.null(ybreaks)) {
    p <- p + scale_y_continuous(limits = ylim, breaks = ybreaks, expand = expansion(mult = c(0.02, 0.05)))
  }
  
  ggsave(file.path(target_dir, paste0(outfile, ".pdf")), p,
         width = width_in, height = height_in, units = "in", device = device_pdf)
  ggsave(file.path(target_dir, paste0(outfile, ".png")), p,
         width = width_in, height = height_in, units = "in", dpi = 300)
  
  return(p)
}

# ---------- DIAGNOSTIK ----------
diagnose_var(df_person, corsi_product_score, "Working memory (Corsi product score)")
diagnose_var(df_person, flankereffect,       "Inhibition (ms)")
diagnose_var(df_person, nl_switchcost,       "Cognitive flexibility (Switch cost)")


# ---------- PLOTS ----------

# Working Memory:
p_wm <- make_barplot_se(
  df_person,
  yvar        = corsi_product_score,
  ylab        = "Product Score",
  title       = "Working Memory",
  outfile     = "EF_working_memory_by_sport_expertise",
  show_legend = TRUE          # Legende NUR hier
)

# Inhibition (ms):
p_inh <- make_barplot_se(
  df_person,
  yvar        = flankereffect,
  ylab        = "Flanker Effect (ms)",
  title       = "Inhibition",
  outfile     = "EF_inhibition_by_sport_expertise",
  show_legend = FALSE,
  ylim        = c(-25, 100),                  
  ybreaks     = seq(-25, 100, 25) 
)

# Cognitive Flexibility (ms):
p_cf <- make_barplot_se(
  df_person,
  yvar        = nl_switchcost,
  ylab        = "Switch Cost (ms)",
  title       = "Cognitive Flexibility",
  outfile     = "EF_cognitive_flexibility_by_sport_expertise",
  show_legend = FALSE,
  ylim        = c(0, 600),                  
  ybreaks     = seq(0, 600, 100) 
)

# Anzeigen
p_wm; p_inh; p_cf

