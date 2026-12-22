# 0  SETUP --------------------------------------------------------------------

library(tidyverse)
library(lme4)
library(patchwork)
library(sf)
library(spdep)
library(gt)
library(gtsummary)
library(purrr)
library(rlang)
library(tidyselect)
library(lavaan)

# RUN Data Wrangling Script first! ####

set.seed(1234)                # bootstrap CIs
n_boot   <- 1000               # parametric bootstrap iterations (ICC CIs)
data_dir <- "./1_analysis_data"
cdbk_file <- file.path("./0_data/collective_nature_of_pejudice_codebook.xlsx")
plot_dir <- "./4_plots"
dir.create(plot_dir, showWarnings = FALSE)


# HELPER FUNCTIONS ####
report_desc <- function(data, variables, study) {
  
  fmt2 <- function(x) sub("\\.00$", "", sprintf("%.2f", x))
  
  tab_desc <-
    data |>
    select({{ variables }}) |>
    pivot_longer(everything()) |>
    mutate(
      wave = str_extract(name, "(?<=_w)\\d+$"),
      name = str_remove(name, "_w\\d+$"),
      name = factor(name, levels = unique(name))
    ) |>
    filter(!is.na(value)) |>
    group_by(name, wave) |>                    # wichtig: wave hier mit gruppieren
    summarise(
      n = n(),
      Mean = sprintf("%1.2f", mean(value, na.rm = TRUE)),
      SD = sprintf("%1.2f", sd(value, na.rm = TRUE)),
      msd = paste0(Mean," (",SD,")"),
      Md = sprintf("%1.0f", median(value, na.rm = TRUE)),
      Min = min(value, na.rm = TRUE),
      Max = max(value, na.rm = TRUE),
      Range = Max-Min,
      across(c("Min","Max","Range"),~fmt2(.)),
      .groups = "drop"
    ) |>
    mutate(
      name = str_replace_all(name, "_", " "),
      name = str_remove_all(name, "prj "),
      name = str_to_title(name),
      wave = if_else(is.na(wave), NA_character_, paste("Wave", wave))
    )
  
  # Wave-Spalte entfernen, wenn sie fehlt oder nur NA enthält
  has_waves <- "wave" %in% names(tab_desc) && any(!is.na(tab_desc$wave))
  if (!has_waves) {
    tab_desc <- select(tab_desc, -any_of("wave"))
  }
  
  labels <- list(name = "Variable", n = "N",msd = "M (SD)")
  if (has_waves) labels$wave <- "Wave"
  
  tab_desc |>
    select(-c(Mean,SD)) |> 
    gt() |>
    cols_label(.list = labels) |>
    sub_missing(missing_text = "") |>
    tab_caption(caption = md(paste("Descriptive statitics of variables from", study)))
}


read_codebook <- function(sheet) openxlsx::read.xlsx(cdbk_file, sheet = sheet)



cor_table <- function(data, x, targets,
                      method     = c("pearson", "spearman", "kendall"),
                      conf_level = 0.95,
                      p_adjust   = "none",      # z. B. "holm", "BH", "bonferroni"
                      digits     = 2,
                      labels     = NULL,        # optional: c(prj_1 = "Projekt 1", ...)
                      title      = NULL,
                      highlight  = 0.05,        # p unter diesem Wert fett; NULL = aus
                      return_data = FALSE) {
  
  method <- match.arg(method)
  x_name <- as_name(ensym(x))                   # rwa oder "rwa"
  target_names <- names(eval_select(enquo(targets), data))
  target_names <- setdiff(target_names, x_name)
  
  if (length(target_names) == 0) abort("Keine Target-Variablen ausgewählt.")
  
  z_crit <- qnorm(1 - (1 - conf_level) / 2)
  
  res <- map_dfr(target_names, function(t) {
    d <- na.omit(data.frame(x = data[[x_name]], y = data[[t]]))   # paarweise vollständig
    n <- nrow(d)
    if (n < 5) {
      return(tibble(target = t, n = n, r = NA_real_,
                    ci_lo = NA_real_, ci_hi = NA_real_, p = NA_real_))
    }
    
    ct <- suppressWarnings(
      cor.test(d$x, d$y, method = method, conf.level = conf_level, exact = FALSE)
    )
    r <- unname(ct$estimate)
    
    ci <- if (method == "pearson") {
      ct$conf.int
    } else {
      # Fisher-z mit Bonett & Wright (Spearman) bzw. Fieller et al. (Kendall)
      se <- if (method == "spearman") sqrt((1 + r^2 / 2) / (n - 3)) else sqrt(0.437 / (n - 4))
      tanh(atanh(r) + c(-1, 1) * z_crit * se)
    }
    
    tibble(target = t, n = n, r = r, ci_lo = ci[1], ci_hi = ci[2], p = ct$p.value)
  })
  
  res$p <- p.adjust(res$p, method = p_adjust)
  
  if (!is.null(labels)) {
    res$target <- ifelse(res$target %in% names(labels), labels[res$target], res$target)
  }
  
  if (return_data) return(res)
  
  # Formatierung im APA-Stil (ohne führende Null)
  num <- function(v) sub("^(-?)0\\.", "\\1.", formatC(v, digits = digits, format = "f"))
  fmt_p <- function(p) ifelse(is.na(p), "–",
                              ifelse(p < .001, "< .001", sub("^0\\.", ".", formatC(p, 3, format = "f"))))
  
  is_sig <- if (is.null(highlight)) rep(FALSE, nrow(res)) else (!is.na(res$p) & res$p < highlight)
  
  tab_df <- res |>
    mutate(
      coef_txt = ifelse(is.na(r), "–", num(r)),
      coef_txt = ifelse(is_sig, paste0("**", coef_txt, "**"), coef_txt),
      ci_txt   = ifelse(is.na(r), "", paste0("[", num(ci_lo), ", ", num(ci_hi), "]")),
      coef     = paste0(coef_txt, "  \n", ci_txt),   # Markdown-Zeilenumbruch
      p_f      = fmt_p(p),
      target = str_replace_all(target,"_"," "),
      target = str_remove_all(target,"prj"),
      target = str_to_title(target)
    )
  
  coef_label <- switch(method, pearson = "r", spearman = "ρ", kendall = "τ")
  ci_label   <- paste0(round(conf_level * 100), "% CI")
  
  tbl <- tab_df |>
    select(target, n, coef, p_f) |>
    gt() |>
    fmt_markdown(columns = coef) |>
    cols_label(
      target = "Target",
      n      = "n",
      coef   = md(paste0("*", coef_label, "*  \n", ci_label)),
      p_f    = if (p_adjust == "none") md("*p*") else md(paste0("*p* (", p_adjust, ")"))
    ) |>
    cols_align("left",   columns = target) |>
    cols_align("center", columns = coef) |>
    cols_align("right",  columns = c(n, p_f)) |>
    tab_header(
      title    = title %||% paste0("Correlation",toupper(x_name)," ~ Prejudice")
      )
  
  if (any(is_sig)) {
    tbl <- tbl |>
      tab_style(style = cell_text(weight = "bold"),
                locations = cells_body(columns = p_f, rows = which(is_sig)))
  }
  
  tbl
}

icc_ci <- function(target, cluster, data, nsim = 1000, seed = 123) {
  f   <- reformulate(sprintf("(1 | %s)", cluster), response = sprintf("prj_%s_lin", target))
  m   <- lmer(f, data = data)
  icc <- function(m) { v <- as.data.frame(VarCorr(m))$vcov; v[1] / sum(v) }
  ci  <- quantile(bootMer(m, icc, nsim = nsim, seed = seed)$t, c(.025, .975), na.rm = TRUE)
  sprintf("%.2f [%.2f, %.2f]", icc(m), ci[1], ci[2])
}

# Tabelle: Targets = Zeilen, Clusterebene = Spalten
icc_table <- function(data, targets = prj_4, nsim = 1000) {
  tibble(
    Target             = unname(targets),
    `Regional cluster` = map_chr(names(targets), icc_ci, cluster = "region_id", data = data, nsim = nsim),
    `Country cluster`  = map_chr(names(targets), icc_ci, cluster = "cntry_lbl", data = data, nsim = nsim)
  )
}


report_lmer <- function(models,
                        model_names  = NULL,
                        term_labels  = NULL,   # z. B. c(rwa = "RWA", age = "Age")
                        group_labels = NULL,   # z. B. c(case = "Participant", prj_target = "Target")
                        digits   = 2,
                        ci_level = 0.95,
                        title    = NULL) {
  
  if (inherits(models, "merMod")) models <- list(models)
  k <- length(models)
  if (is.null(model_names)) {
    model_names <- if (!is.null(names(models))) names(models) else paste("Model", seq_len(k))
  }
  
  f     <- function(x, d = digits) formatC(x, digits = d, format = "f")
  stars <- function(p) case_when(p < .001 ~ "***", p < .01 ~ "**", p < .05 ~ "*", .default = "")
  lab   <- function(x, dict) {
    if (is.null(dict)) return(x)
    out <- unname(dict[x]); ifelse(is.na(out), x, out)
  }
  z <- qnorm(1 - (1 - ci_level) / 2)
  all_groups <- unique(unlist(map(models, \(m) names(ngrps(m)))))
  
  # ---- Fixed Effects --------------------------------------------------------
  fixed <- map2(models, seq_len(k), \(m, i) {
    co  <- summary(m)$coefficients
    est <- co[, "Estimate"]
    se  <- co[, "Std. Error"]
    p   <- if ("Pr(>|t|)" %in% colnames(co)) co[, "Pr(>|t|)"]   # lmerTest (Satterthwaite)
    else 2 * pnorm(-abs(est / se))                       # sonst Normalapproximation
    tibble(
      term = rownames(co),
      !!paste0("est_", i) := paste0(f(est), stars(p), " (", f(se), ")"),
      !!paste0("ci_",  i) := paste0("[", f(est - z * se), ", ", f(est + z * se), "]")
    )
  }) |>
    reduce(full_join, by = "term") |>
    mutate(label   = if_else(term == "(Intercept)", "Intercept", lab(term, term_labels)),
           section = "Fixed Effects")
  
  # ---- Random Effects -------------------------------------------------------
  random <- map2(models, seq_len(k), \(m, i) {
    vc  <- as.data.frame(VarCorr(m))
    s2  <- vc$vcov[vc$grp == "Residual"]
    ri  <- vc[vc$grp != "Residual" & vc$var1 == "(Intercept)" & is.na(vc$var2), ]
    tau <- setNames(ri$vcov, ri$grp)
    g   <- names(tau)
    ng  <- ngrps(m)
    tot <- s2 + sum(tau)
    vf  <- var(as.vector(getME(m, "X") %*% fixef(m)))           # Varianz der Fixed Effects
    r2m <- vf / (vf + tot)
    r2c <- (vf + sum(tau)) / (vf + tot)
    
    tibble(
      type = c(1, rep(2, length(g)), rep(3, length(g)), rep(4, length(g)), 5, 6),
      grp  = c(NA, g, g, g, NA, NA),
      !!paste0("est_", i) := c(f(s2), f(tau), f(tau / tot), as.character(ng[g]),
                               f(s2 / tot), paste0(f(r2m, 3), " / ", f(r2c, 3)))
    )
  }) |>
    reduce(full_join, by = c("type", "grp")) |>
    arrange(type, match(grp, all_groups)) |>
    mutate(gl = lab(grp, group_labels),
           label = case_when(type == 1 ~ "σ²",
                             type == 2 ~ paste("τ₀₀", gl),
                             type == 3 ~ paste("ICC", gl),
                             type == 4 ~ paste("N", gl),
                             type == 5 ~ "Residual",
                             type == 6 ~ "Marginal R² / Conditional R²"),
           section = "Random Effects")
  
  cols <- as.vector(rbind(paste0("est_", seq_len(k)), paste0("ci_", seq_len(k))))
  
  tab <- bind_rows(fixed, random) |>
    select(section, label, any_of(cols)) |>
    mutate(across(all_of(cols), \(x) replace_na(x, "")))
  
  tbl <- gt(tab, groupname_col = "section", rowname_col = "label") |>
    cols_label(.list = setNames(
      as.list(rep(c("β (SE)", paste0(round(ci_level * 100), "% CI")), k)), cols)) |>
    cols_align("center", columns = all_of(cols)) |>
    tab_source_note(paste0("* p < .05, ** p < .01, *** p < .001. ",
                           round(ci_level * 100), "% CI: Wald."))
  
  for (i in seq_len(k)) {
    tbl <- tab_spanner(tbl, label = model_names[i],
                       columns = all_of(c(paste0("est_", i), paste0("ci_", i))))
  }
  if (!is.null(title)) tbl <- tab_header(tbl, title = title)
  
  tbl
}

report_mi_fit <- function(models) {
  measures <- c("chisq.scaled", "df.scaled", "pvalue.scaled",
                "cfi.robust", "tli.robust", "rmsea.robust", "srmr")
  
  result <- tibble()
  
  for (m in names(models)) {
    fit <- fitMeasures(models[[m]], measures)
    row <- as_tibble(as.list(unclass(fit))) %>%
      mutate(model = m, .before = 1)
    result <- bind_rows(result, row)
  }
  
  result %>%
    mutate(across(c(cfi.robust, tli.robust, rmsea.robust, srmr),
                  ~ .x - lag(.x), .names = "d_{.col}"))
}

# TABLE A1 ####

cdbk_1[which(cdbk_1$scale == "RWA"),c("german_item_original","english_item_translation","subscale")] |>
  mutate(subscale = str_to_title(str_replace_all(subscale,"_"," "))) |>
  gt() |> 
  cols_label(german_item_original = "German Item", english_item_translation = "English Item")

# TABLE A2 ####

cdbk_1[which(cdbk_1$scale == "SDO"),c("german_item_original","english_item_translation","coding")] |>
  gt() |> 
  cols_label(german_item_original = "German Item", english_item_translation = "English Item")

# TABLE A3 ####

cdbk_3[which(cdbk_3$scale == "SDO"),c("german_item_original","english_item_translation","coding")] |>
  unique() |>
  gt() |> 
  cols_label(german_item_original = "German Item", english_item_translation = "English Item")


# TABLE A4 ####

list(`1` = cdbk_1, `2` = cdbk_2, `3` = cdbk_3) |>
  bind_rows(.id = "study") |>
  filter(scale == "Prejudice") |>
  select(study, german_item_original, english_item_translation) |>
  group_by(english_item_translation) |>
  summarise(
    german_item_original = first(german_item_original),
    Studies = paste(sort(unique(study)), collapse = ", "),
    .groups = "drop"
  ) |>
  select(german_item_original, english_item_translation, Studies) |>
  gt() |>
  cols_label(
    german_item_original     = "German Item",
    english_item_translation = "English Item",
    Studies                  = "Studies"
  )

# TABLE A5 ####
mget(paste0("ds", 1:5, "_wde")) |>
  set_names(paste("Study", 1:5)) |>
  map(\(d) d |>
        rename(any_of(c(polid = "polid_raw"))) |>      
        select(age, gender, education, polid)) |>
  bind_rows(.id = "study") |>
  mutate(
    across(c(gender,education),~as.factor(.)),
    gender = droplevels(gender),
    gender = str_to_title(gender)
  ) |> 
  tbl_summary(
    by        = study,
    type      = list(c(age, polid) ~ "continuous2"),     # metrisch, mehrzeilig
    statistic = list(
      all_continuous2()  ~ c("{mean}", "{sd}"),          # M und SD als eigene Zeilen
      all_categorical()  ~ "{p}%"                        # nur Prozent
    ),
    digits    = list(all_continuous2() ~ 2, all_categorical() ~ 1),
    label     = list(age ~ "Age", gender ~ "Gender",
                     education ~ "Education", polid ~ "Political identification"),
    missing   = "ifany"                                     # oder "ifany"
  ) |>
  modify_header(all_stat_cols() ~ "**{level}**  \nN = {n}") |>
  as_gt()

# TABLE A6 ####
report_desc(data = ds1_wde, variables = c(rwa, sdo, polid, starts_with("prj_")), study = "Study 1")

# TABLE A7 ###
report_desc(data = ds2_wde, variables = c(rwa, sdo, polid, starts_with("prj_")), study = "Study 2")

# TABLE A8 ####
report_desc(data = ds3_wde, variables = c(starts_with("rwa_w"), starts_with("sdo_w"),polid, matches("^prj_.*_w\\d$")), study = "Study 3")

psych::alpha(ds3_wde[,grep("rwa_[0-9]+_w1",names(ds3_wde))])[1]
psych::alpha(ds3_wde[,grep("rwa_[0-9]+_w2",names(ds3_wde))])[1]
psych::alpha(ds3_wde[,grep("rwa_[0-9]+_w3",names(ds3_wde))])[1]

psych::alpha(ds3_wde[,grep("sdo_[0-9]+_w1",names(ds3_wde))])[1]
psych::alpha(ds3_wde[,grep("sdo_[0-9]+_w2",names(ds3_wde))])[1]
psych::alpha(ds3_wde[,grep("sdo_[0-9]+_w3",names(ds3_wde))])[1]

# TABLE A9 ####
cor_table(ds1_wde, rwa, starts_with("prj_"))
cor_table(ds1_wde, sdo, starts_with("prj_"))

# TABLE A10 ####
cor_table(ds2_wde, rwa, starts_with("prj_"))
cor_table(ds2_wde, sdo, starts_with("prj_"))

# TABLE A11 ####
ds3_wde |> select(ends_with("_w1")) |> cor_table(rwa_w1, starts_with("prj_"))
ds3_wde |> select(ends_with("_w2")) |> cor_table(rwa_w2, starts_with("prj_"))
ds3_wde |> select(ends_with("_w3")) |> cor_table(rwa_w3, starts_with("prj_"))

# TABLE A12 ####
ds3_wde |> select(ends_with("_w1")) |> cor_table(sdo_w1, starts_with("prj_"))
ds3_wde |> select(ends_with("_w2")) |> cor_table(sdo_w2, starts_with("prj_"))
ds3_wde |> select(ends_with("_w3")) |> cor_table(sdo_w3, starts_with("prj_"))

# TABLE A13 ####

m1 <- lmer(prj_rating ~ (1|case), data = ds1_lng)
m2 <- lmer(prj_rating ~ (1|case) + (1|prj_target), data = ds1_lng)
m3 <- lmer(prj_rating ~ (1|case) + (1|prj_target) + rwa_scl, data = ds1_lng)
m4 <- lmer(prj_rating ~ (1|case) + (1|prj_target) + rwa_scl + gender + age + education + polid, data = ds1_lng)

report_lmer(
    list(m1, m2, m3, m4),
    group_labels = c(case = "Participant", prj_target = "Target"),
    term_labels  = c(rwa = "RWA", age = "Age", polid = "Political identification",
                     genderfemale = "Gender: female")
)

# TABLE A14 ####

m1 <- lmer(prj_rating ~ (1|case),                                                               data = ds1_lng)
m2 <- lmer(prj_rating ~ (1|case) + (1|prj_target),                                              data = ds1_lng)
m3 <- lmer(prj_rating ~ (1|case) + (1|prj_target) + sdo_scl,                                    data = ds1_lng)
m4 <- lmer(prj_rating ~ (1|case) + (1|prj_target) + sdo_scl + gender + age + education + polid, data = ds1_lng)

report_lmer(
  list(m1, m2, m3, m4),
  group_labels = c(case = "Participant", prj_target = "Target"),
  term_labels  = c(rwa = "RWA", age = "Age", polid = "Political identification",
                   genderfemale = "Gender: female")
)

# TABLE A15 ####

m1 <- lmer(prj_rating ~ (1|case),                                                               data = ds2_lng)
m2 <- lmer(prj_rating ~ (1|case) + (1|prj_target),                                              data = ds2_lng)
m3 <- lmer(prj_rating ~ (1|case) + (1|prj_target) + rwa_scl,                                    data = ds2_lng)
m4 <- lmer(prj_rating ~ (1|case) + (1|prj_target) + rwa_scl + gender + age + education + polid, data = ds2_lng)

report_lmer(
  list(m1, m2, m3, m4),
  group_labels = c(case = "Participant", prj_target = "Target"),
  term_labels  = c(rwa = "RWA", age = "Age", polid = "Political identification",
                   genderfemale = "Gender: female")
)

# TABLE A16 ####

m1 <- lmer(prj_rating ~ (1|case),                                                           data = ds2_lng)
m2 <- lmer(prj_rating ~ (1|case) + (1|prj_target),                                          data = ds2_lng)
m3 <- lmer(prj_rating ~ (1|case) + (1|prj_target) + sdo_scl,                                    data = ds2_lng)
m4 <- lmer(prj_rating ~ (1|case) + (1|prj_target) + sdo_scl + gender + age + education + polid, data = ds2_lng)

report_lmer(
  list(m1, m2, m3, m4),
  group_labels = c(case = "Participant", prj_target = "Target"),
  term_labels  = c(rwa = "RWA", age = "Age", polid = "Political identification",
                   genderfemale = "Gender: female")
)

# TABLE A17 ####

m1 <- lmer(prj_rating ~ (1 | case) + (1 | prj_target),                                                                    data = ds3_lng)
m2 <- lmer(prj_rating ~ (1 | case) + (1 | prj_target) + (1|prj_target:case),                                              data = ds3_lng)
m3 <- lmer(prj_rating ~ (1 | case) + (1 | prj_target) + (1|prj_target:case) + rwa_scl,                                    data = ds3_lng)
m4 <- lmer(prj_rating ~ (1 | case) + (1 | prj_target) + (1|prj_target:case) + rwa_scl + gender + age + education + polid, data = ds3_lng)

report_lmer(
  list(m1, m2, m3, m4),
  group_labels = c(case = "Participant", prj_target = "Target"),
  term_labels  = c(rwa = "RWA", age = "Age", polid = "Political identification",
                   genderfemale = "Gender: female")
)


# TABLE A18 ####

m1 <- lmer(prj_rating ~ (1 | case) + (1 | prj_target),                                                               data = ds3_lng)
m2 <- lmer(prj_rating ~ (1 | case) + (1 | prj_target) + (1|prj_target:case),                                              data = ds3_lng)
m3 <- lmer(prj_rating ~ (1 | case) + (1 | prj_target) + (1|prj_target:case) + sdo_scl,                                    data = ds3_lng)
m4 <- lmer(prj_rating ~ (1 | case) + (1 | prj_target) + (1|prj_target:case) + sdo_scl + gender + age + education + polid, data = ds3_lng)

report_lmer(
  list(m1, m2, m3, m4),
  group_labels = c(case = "Participant", prj_target = "Target"),
  term_labels  = c(rwa = "RWA", age = "Age", polid = "Political identification",
                   genderfemale = "Gender: female")
)

# TABLE B1 ####

cdbk_4[which(cdbk_4$scale == "Traditionalism"),c("full_item","coding")] |> 
  gt()|> 
  cols_label(
    full_item = "Full Item",coding = "Coding"
  ) |> 
  tab_footnote(
    footnote = unique(cdbk_4[which(cdbk_4$scale == "Traditionalism"),"introduction"]),
    locations = cells_column_labels(columns = full_item)
  )|>
  tab_footnote(
    footnote = unique(cdbk_4[which(cdbk_4$scale == "Traditionalism"),"response_scale"]),
    locations = cells_column_labels(columns = full_item)
  )


# TABLE B2 ####

cdbk_4[grep("^Prej",cdbk_4$scale),c("full_item","scale","coding")] |> 
  mutate(
    scale = str_remove_all(scale,"Prejudice_"),
    scale = str_replace_all(scale,"_"," "),
    scale = str_to_title(scale)
    ) |> 
  gt() |> 
  cols_label(
    scale = "Target Scale",full_item = "Full Item",coding = "Coding"
  ) |>
  tab_footnote(
    footnote  = cdbk_4$response_scale[grep("^Prej", cdbk_4$scale)][1],
    locations = cells_body(columns = full_item, 
                           rows = full_item == cdbk_4$full_item[grep("^Prej", cdbk_4$scale)][1])
  ) |>
  tab_footnote(
    footnote  = cdbk_4$response_scale[grep("^Prej", cdbk_4$scale)][2],
    locations = cells_body(columns = full_item, 
                           rows = full_item == cdbk_4$full_item[grep("^Prej", cdbk_4$scale)][2])
  ) |>
  tab_footnote(
    footnote  = cdbk_4$response_scale[grep("^Prej", cdbk_4$scale)][3],
    locations = cells_body(columns = full_item, 
                           rows = full_item == cdbk_4$full_item[grep("^Prej", cdbk_4$scale)][3])
  ) |>
  tab_footnote(
    footnote  = cdbk_4$response_scale[grep("^Prej", cdbk_4$scale)][4],
    locations = cells_body(columns = full_item, 
                           rows = full_item == cdbk_4$full_item[grep("^Prej", cdbk_4$scale)][4])
  ) |>
  tab_footnote(
    footnote  = cdbk_4$response_scale[grep("^Prej", cdbk_4$scale)][8],
    locations = cells_body(columns = full_item, 
                           rows = full_item == cdbk_4$full_item[grep("^Prej", cdbk_4$scale)][8])
  )

# TABLE B3 ####
report_desc(data = ds4_wde, 
            variables = c(trad_raw, polid_raw, matches("prj_[a-z,0-9]+_raw$")), 
            study = "Study 4"
            )

# TABLE B4 ####
ds4_wde |> 
  select(cntry_lbl,trad_raw,polid_raw,matches("prj_[a-z,0-9]+_raw$")) |> 
  pivot_longer(-cntry_lbl) |> 
  group_by(cntry_lbl,name) |>
  summarise(
    n = n(),
    msd = paste0(sprintf("%1.2f",mean(value,na.rm = T))," (",sprintf("%1.2f",sd(value,na.rm = T)),")"),
    .groups = "drop"
  ) |> 
  mutate(name = str_remove_all(name,"prj_|_raw"),
         name = str_to_title(name)) |> 
  pivot_wider(names_from = name,values_from = msd) |> 
  select(cntry_lbl,n,Trad,Polid,
         Immigrants,Gay,Women,Unemployed,Age20,Age70) |>
  gt()

# TABLE B5 ####

ds4_wde |> 
  select(cntry_lbl,trad_raw,polid_raw,matches("prj_[a-z,0-9]+_raw$")) |> 
  correlation::correlation() |> 
  as_tibble() |> 
  mutate(
    across(c("Parameter1","Parameter2"),~str_remove_all(.,"prj_|_raw")),
    across(c("Parameter1","Parameter2"),~str_to_title(.)),
    p = case_when(p < .0001 ~ "<.0001",TRUE ~ sprintf("%1.3f",p)),
    across(where(is.numeric),~sprintf("%1.2f",.)),
    ci95 = paste0("[",CI_low,", ",CI_high,"]")
  ) |> 
  select(starts_with("Para"),n_Obs,r,ci95,p) |> 
  gt() |> 
  cols_label(
    n_Obs = "N", ci95 = "95% CI"
  )

# TABLE B6 ####

cfi_dat <- 
  ds4 |> 
  select(
    #Grouping Variable: Country
    cntry_lbl,
    #Traditionalism
    trad_1,trad_2,trad_3,trad_4,trad_5,
    #Prejudice
    prj_immi_1, prj_immi_2, prj_immi_3, prj_gay_1,prj_wmn_1, prj_wmn_2, prj_unempl_1, prj_age20, prj_age70
  ) |> 
  mutate(
    across(where(is.numeric), ~as.numeric(scale(.)),.names = "{.col}_scl")
  )

trd_inv <- '
trd_cfa =~ trad_1 + trad_2 + trad_3 + trad_4 + trad_5
'

trd.config <- cfa(trd_inv, data = cfi_dat, group = "cntry_lbl", estimator = 'MLM')
trd.metric <- cfa(trd_inv, data = cfi_dat, group = "cntry_lbl", estimator = 'MLM', 
                  group.equal ="loadings")
trd.scalar <- cfa(trd_inv, data = cfi_dat, group = "cntry_lbl", estimator = 'MLM', 
                  group.equal = c("loadings", "intercepts"))


fitMeasures(trd.config, c("chisq", "df", "pvalue", "cfi","tli", "rmsea", "srmr"))
fitMeasures(trd.metric, c("chisq", "df", "pvalue", "cfi","tli", "rmsea", "srmr"))
fitMeasures(trd.scalar, c("chisq", "df", "pvalue", "cfi","tli", "rmsea", "srmr"))

fitmeasures(trd.config,"cfi") - fitmeasures(trd.metric,"cfi")
fitmeasures(trd.config,"srmr") - fitmeasures(trd.metric,"srmr")
fitmeasures(trd.config,"rmsea") - fitmeasures(trd.metric,"rmsea")

lavTestLRT(trd.config, trd.metric, trd.scalar)

report_mi_fit(list(
  configural = trd.config,
  metric     = trd.metric,
  scalar     = trd.scalar
)) |> 
  mutate(across(where(is.numeric),~sprintf("%1.2f",.))) |> 
  gt()


# TABLE B7 ####

# Define model
trgt_inv <- '
immigrants =~ prj_immi_1 + prj_immi_2 + prj_immi_3
women      =~ prj_wmn_1 + prj_wmn_2
'

trgt.config <- cfa(trgt_inv, data = cfi_dat, group = "cntry_lbl", estimator = "MLR")
trgt.metric <- cfa(trgt_inv, data = cfi_dat, group = "cntry_lbl", estimator = "MLR",
                   group.equal = "loadings")
trgt.scalar <- cfa(trgt_inv, data = cfi_dat, group = "cntry_lbl", estimator = "MLR",
                   group.equal = c("loadings","Intercepts"))

fitMeasures(trgt.config, c("chisq", "df", "pvalue", "cfi","tli", "rmsea", "srmr"))


report_mi_fit(list(
  configural = trgt.config,
  metric     = trgt.metric,
  scalar     = trgt.scalar
)) |> 
  mutate(across(where(is.numeric),~sprintf("%1.2f",.))) |> 
  gt()

# TABLE B8 ####
prj_4 <- c(immigrants = "Immigrants", gay = "Gay people", unemployed = "Unemployed people",
           women = "Women", age20 = "People in their 20s",
           age70 = "People over 70")

icc_table(ds4_wde, nsim = 1000) |> 
  gt()


# TABLE B9 ####
ds4_lng <- ds4_wde |>
  select(case, region_id,cntry_lbl, trad_scl, polid_scl, all_of(paste0("prj_", names(prj_4), "_lin")),age,gender,education) |>
  pivot_longer(starts_with("prj_"), names_to = "prj_target", values_to = "prj_rating")


m1 <- lme4::lmer(prj_rating ~ (1|case) + (1|prj_target), data = ds4_lng)
m2 <- lme4::lmer(prj_rating ~ (1|case) + (1|prj_target) + (1|region_id:prj_target), data = ds4_lng)
m3 <- lme4::lmer(prj_rating ~ (1|case) + (1|prj_target) + (1|region_id:prj_target) + trad_scl, data = ds4_lng)
m4 <- lme4::lmer(prj_rating ~ (1|case) + (1|prj_target) + (1|region_id:prj_target) + polid_scl, data = ds4_lng)

report_lmer(
  list(m1, m2, m3, m4),
  group_labels = c(case = "Participant", prj_target = "Target"),
  term_labels  = c(trad_scl = "Traditionalism", polid_scl = "Political Identification")
)

# TABLE B10 ####

m1 <- lme4::lmer(prj_rating ~ (1|case) + (1|prj_target) +                                        age + gender + education, data = ds4_lng)
m2 <- lme4::lmer(prj_rating ~ (1|case) + (1|prj_target) + (1|region_id:prj_target) +             age + gender + education, data = ds4_lng)
m3 <- lme4::lmer(prj_rating ~ (1|case) + (1|prj_target) + (1|region_id:prj_target) + trad_scl  + age + gender + education, data = ds4_lng)
m4 <- lme4::lmer(prj_rating ~ (1|case) + (1|prj_target) + (1|region_id:prj_target) + polid_scl + age + gender + education, data = ds4_lng)

report_lmer(
  list(m1, m2, m3, m4),
  group_labels = c(case = "Participant", prj_target = "Target"),
  term_labels  = c(trad_scl = "Traditionalism", polid_scl = "Political Identification")
)

# TABLE B11 ####

m1 <- lme4::lmer(prj_rating ~ (1|case) + (1|prj_target), data = ds4_lng)
m2 <- lme4::lmer(prj_rating ~ (1|case) + (1|prj_target) + (1|cntry_lbl:prj_target), data = ds4_lng)
m3 <- lme4::lmer(prj_rating ~ (1|case) + (1|prj_target) + (1|cntry_lbl:prj_target) + trad_scl, data = ds4_lng)
m4 <- lme4::lmer(prj_rating ~ (1|case) + (1|prj_target) + (1|cntry_lbl:prj_target) + polid_scl, data = ds4_lng)

report_lmer(
  list(m1, m2, m3, m4),
  group_labels = c(case = "Participant", prj_target = "Target"),
  term_labels  = c(trad_scl = "Traditionalism", polid_scl = "Political Identification")
)


# TABLE B12 ####

m1 <- lme4::lmer(prj_rating ~ (1|case) + (1|prj_target) +                                        age + gender + education, data = ds4_lng)
m2 <- lme4::lmer(prj_rating ~ (1|case) + (1|prj_target) + (1|cntry_lbl:prj_target) +             age + gender + education, data = ds4_lng)
m3 <- lme4::lmer(prj_rating ~ (1|case) + (1|prj_target) + (1|cntry_lbl:prj_target) + trad_scl  + age + gender + education, data = ds4_lng)
m4 <- lme4::lmer(prj_rating ~ (1|case) + (1|prj_target) + (1|cntry_lbl:prj_target) + polid_scl + age + gender + education, data = ds4_lng)

report_lmer(
  list(m1, m2, m3, m4),
  group_labels = c(case = "Participant", prj_target = "Target"),
  term_labels  = c(trad_scl = "Traditionalism", polid_scl = "Political Identification")
)

# TABLE C1 ####

cdbk_5[which(cdbk_5$scale == "Traditionalism"),c("full_item","coding")] |> 
  gt()|> 
  cols_label(
    full_item = "Full Item",coding = "Coding"
  ) |> 
  tab_footnote(
    footnote = unique(cdbk_4[which(cdbk_4$scale == "Traditionalism"),"introduction"]),
    locations = cells_column_labels(columns = full_item)
  )|>
  tab_footnote(
    footnote = unique(cdbk_4[which(cdbk_4$scale == "Traditionalism"),"response_scale"]),
    locations = cells_column_labels(columns = full_item)
  )

# TABLE C2 ####

cdbk_5[grepl("Prejudice",cdbk_5$scale),c("full_item","scale","coding")] |> 
  mutate(
    scale = str_remove_all(scale,"Prejudice_"),
    scale = str_replace_all(scale,"_"," "),
    scale = str_to_title(scale)
    ) |> 
  gt()|> 
  cols_label(
    full_item = "Full Item",coding = "Coding",scale = "Target Group"
  ) |> 
  tab_footnote(
    footnote = unique(cdbk_5[grepl("Prejudice_gay",cdbk_5$scale),"response_scale"]),
    locations = cells_body(
      columns = full_item,
      rows = 1:3
    )
  )|>
  tab_footnote(
    footnote = unique(cdbk_5[grepl("Prejudice_immigrants",cdbk_5$scale),"response_scale"][1]),
    locations = cells_body(columns = full_item,rows = 4)
  ) |>
  tab_footnote(
    footnote = unique(cdbk_5[grepl("Prejudice_immigrants",cdbk_5$scale),"response_scale"][2]),
    locations = cells_body(columns = full_item,rows = 5)
  ) |>
  tab_footnote(
    footnote = unique(cdbk_5[grepl("Prejudice_immigrants",cdbk_5$scale),"response_scale"][3]),
    locations = cells_body(columns = full_item,rows = 6)
  )

# TABLE C3 ####
report_desc(data = ds5_wde, variables = c(trad, polid, anti_gay,anti_mig), study = "Study 5")

psych::alpha(ds5[,paste0("trad_",seq(1:5))])
psych::alpha(ds5[,paste0("prj_gay_",seq(1:3))])
psych::alpha(ds5[,paste0("prj_immi_",seq(1:3))])


# TABLE C4 ####
ds5_wde |> 
  select(trad,polid,anti_gay,anti_mig,rgn_lvl_trad,rgn_lvl_polid, rgn_lvl_anti_gay,rgn_lvl_anti_mig) |> 
  correlation::correlation() |> 
  as_tibble() |> 
  mutate(
    across(c("Parameter1","Parameter2"),~str_remove_all(.,"prj_|_raw")),
    across(c("Parameter1","Parameter2"),~str_to_title(.)),
    p = case_when(p < .0001 ~ "<.0001",TRUE ~ sprintf("%1.3f",p)),
    across(where(is.numeric),~sprintf("%1.2f",.)),
    ci95 = paste0("[",CI_low,", ",CI_high,"]")
  ) |> 
  select(starts_with("Para"),n_Obs,r,ci95,p) |> 
  gt() |> 
  cols_label(
    n_Obs = "N", ci95 = "95% CI"
  )

# TABLE C5 ####

cfi_dat <- 
  ds5 |> 
  select(
    #Grouping Variable: Country
    cntry_lbl,
    #Traditionalism
    trad_1,trad_2,trad_3,trad_4,trad_5,
    #Prejudice
    prj_immi_1, prj_immi_2, prj_immi_3, prj_gay_1,prj_gay_2, prj_gay_3,
  ) |> 
  mutate(
    across(where(is.numeric), ~as.numeric(scale(.)),.names = "{.col}_scl")
  )

trd_inv <- '
trd_cfa =~ trad_1 + trad_2 + trad_3 + trad_4 + trad_5
'

trd.config <- cfa(trd_inv, data = cfi_dat, group = "cntry_lbl", estimator = 'MLM')
trd.metric <- cfa(trd_inv, data = cfi_dat, group = "cntry_lbl", estimator = 'MLM', 
                  group.equal ="loadings")
trd.scalar <- cfa(trd_inv, data = cfi_dat, group = "cntry_lbl", estimator = 'MLM', 
                  group.equal = c("loadings", "intercepts"))


fitMeasures(trd.config, c("chisq", "df", "pvalue", "cfi","tli", "rmsea", "srmr"))
fitMeasures(trd.metric, c("chisq", "df", "pvalue", "cfi","tli", "rmsea", "srmr"))
fitMeasures(trd.scalar, c("chisq", "df", "pvalue", "cfi","tli", "rmsea", "srmr"))

lavTestLRT(trd.config, trd.metric, trd.scalar)

report_mi_fit(list(
  configural = trd.config,
  metric     = trd.metric,
  scalar     = trd.scalar
)) |> 
  mutate(across(where(is.numeric),~sprintf("%1.2f",.))) |> 
  gt()

# TABLE C6 ####

# Define model
trgt_inv <- '
gay_people =~ prj_gay_1 + prj_gay_2 + prj_gay_3
immigrants =~ prj_immi_1 + prj_immi_2 + prj_immi_3
'

trgt.config <- cfa(trgt_inv, data = cfi_dat, group = "cntry_lbl", estimator = "MLR")
trgt.metric <- cfa(trgt_inv, data = cfi_dat, group = "cntry_lbl", estimator = "MLR",
                   group.equal = "loadings")
trgt.scalar <- cfa(trgt_inv, data = cfi_dat, group = "cntry_lbl", estimator = "MLR",
                   group.equal = c("loadings","Intercepts"))

fitMeasures(trgt.config, c("chisq", "df", "pvalue", "cfi","tli", "rmsea", "srmr"))


report_mi_fit(list(
  configural = trgt.config,
  metric     = trgt.metric,
  scalar     = trgt.scalar
)) |> 
  mutate(across(where(is.numeric),~sprintf("%1.2f",.))) |> 
  gt()

# TABLE C7 ####

m1 <- lmer(anti_gay ~ (1|region_cde),            data = ds5_wde, REML = F)
m2 <- lmer(anti_gay ~ cwc_trad + (1|region_cde), data = ds5_wde, REML = F)
m3 <- lmer(anti_gay ~ cwc_trad + cwc_anti_mig + (1|region_cde), data = ds5_wde, REML = F)
m4 <- lmer(anti_gay ~ cwc_trad + cwc_anti_mig + rgn_lvl_anti_mig.gmc + (cwc_trad + cwc_anti_mig|region_cde), data = ds5_wde, REML = F)
m5 <- lmer(anti_gay ~ cwc_trad + cwc_anti_mig + rgn_lvl_anti_mig.gmc + (cwc_trad + cwc_anti_mig|region_cde) + polid + age + education + gender, data = ds5_wde, REML = F)

report_lmer(
  list(m1, m2, m3, m4, m5),
  group_labels = c(case = "Participant"),
  term_labels  = c(cwc_trad = "Traditionalism", cwc_anti_mig = "Individual Level: Prejudice Anti-Immigrant",
                   rgn_lvl_anti_mig.gmc = "Regional Level: Prejudice Anti-Immigrant",
                   polid = "Political Self-Placement",age = "Age")
)

# TABLE C8 ####

m1 <- lmer(anti_mig ~ (1|region_cde),            data = ds5_wde, REML = F)
m2 <- lmer(anti_mig ~ cwc_trad + (1|region_cde), data = ds5_wde, REML = F)
m3 <- lmer(anti_mig ~ cwc_trad + cwc_anti_gay + (1|region_cde), data = ds5_wde, REML = F)
m4 <- lmer(anti_mig ~ cwc_trad + cwc_anti_gay + rgn_lvl_anti_gay.gmc + (cwc_trad + cwc_anti_gay|region_cde), data = ds5_wde, REML = F)
m5 <- lmer(anti_mig ~ cwc_trad + cwc_anti_gay + rgn_lvl_anti_gay.gmc + (cwc_trad + cwc_anti_gay|region_cde) + polid + age + education + gender, data = ds5_wde, REML = F)

report_lmer(
  list(m1, m2, m3, m4, m5),
  group_labels = c(case = "Participant"),
  term_labels  = c(cwc_trad = "Traditionalism", cwc_anti_gay = "Individual Level: Anti-Gay Prejudice",
                   rgn_lvl_anti_gay.gmc = "Regional Level: Anti-Gay Prejudice ",
                   polid = "Political Self-Placement",age = "Age")
)

# TABLE C9 ####

m1 <- lmer(anti_gay ~ (1|cntry_lbl),            data = ds5_wde, REML = F)
m2 <- lmer(anti_gay ~ cwc_trad + (1|cntry_lbl), data = ds5_wde, REML = F)
m3 <- lmer(anti_gay ~ cwc_trad + cwc_anti_mig + (1|cntry_lbl), data = ds5_wde, REML = F)
m4 <- lmer(anti_gay ~ cwc_trad + cwc_anti_mig + cntry_lvl_anti_mig.gmc + (cwc_trad + cwc_anti_mig|cntry_lbl), data = ds5_wde, REML = F)
m5 <- lmer(anti_gay ~ cwc_trad + cwc_anti_mig + cntry_lvl_anti_mig.gmc + (cwc_trad + cwc_anti_mig|cntry_lbl) + polid + age + education + gender, data = ds5_wde, REML = F)

report_lmer(
  list(m1, m2, m3, m4, m5),
  group_labels = c(case = "Participant"),
  term_labels  = c(cwc_trad = "Traditionalism", cwc_anti_mig = "Individual Level: Prejudice Anti-Immigrant",
                   cntry_lvl_anti_mig.gmc = "Country Level: Prejudice Anti-Immigrant",
                   polid = "Political Self-Placement",age = "Age")
)

# TABLE C10 ####

m1 <- lmer(anti_mig ~ (1|cntry_lbl),            data = ds5_wde, REML = F)
m2 <- lmer(anti_mig ~ cwc_trad + (1|cntry_lbl), data = ds5_wde, REML = F)
m3 <- lmer(anti_mig ~ cwc_trad + cwc_anti_gay + (1|cntry_lbl), data = ds5_wde, REML = F)
m4 <- lmer(anti_mig ~ cwc_trad + cwc_anti_gay + cntry_lvl_anti_gay.gmc + (cwc_trad + cwc_anti_gay|cntry_lbl), data = ds5_wde, REML = F)
m5 <- lmer(anti_mig ~ cwc_trad + cwc_anti_gay + cntry_lvl_anti_gay.gmc + (cwc_trad + cwc_anti_gay|cntry_lbl) + polid + age + education + gender, data = ds5_wde, REML = F)

report_lmer(
  list(m1, m2, m3, m4, m5),
  group_labels = c(case = "Participant"),
  term_labels  = c(cwc_trad = "Traditionalism", cwc_anti_mig = "Individual Level: Prejudice Anti-Immigrant",
                   cntry_lvl_anti_mig.gmc = "Country Level: Prejudice Anti-Immigrant",
                   polid = "Political Self-Placement",age = "Age")
)

