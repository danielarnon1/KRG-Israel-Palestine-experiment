# 07_dashboard_data.R
# Assembles dashboard_data.json from the outputs of 00-06 plus respondent-level columns for the in-browser explorer, then injects it into
# dashboard.html between the "// <<DATA" and "// DATA>>" lines (same pattern as the other projects). Source = dashboard_template.html (no data).
# Run order: 00_prepare.R, 01..06, then this file. Run from this folder.
source("lib.R")
o1 <- readRDS("out01_randomization.rds"); o2 <- readRDS("out02_effects.rds"); o3 <- readRDS("out03_heterogeneity.rds")
o4 <- readRDS("out04_correlates.rds");    o5 <- readRDS("out05_descriptives.rds"); sc <- readRDS("out06_scorecard.rds")
tp <- readRDS("typology.rds"); d <- d %>% left_join(tp, by = "id")

r4 <- function(x) if (is.numeric(x)) round(x, 4) else x
rows <- function(df) { df <- as.data.frame(df); df[] <- lapply(df, function(z) if (is.factor(z)) as.character(z) else if (is.numeric(z)) round(z, 4) else z); df }

# ---- meta ------------------------------------------------------------------------------------------------------------------------------
arms <- tibble(key = ARM_LEVELS, label = unname(ARM_LABELS[ARM_LEVELS]), text = unname(ARM_TEXT[ARM_LEVELS]), n = as.integer(table(d$arm)[ARM_LEVELS]))
meta <- list(
  n = nrow(d), fieldwork = list(from = as.character(min(d$date)), to = as.character(max(d$date))),
  gov_n = as.list(table(d$gov)), arms = rows(arms), outcomes = rows(OUTCOMES),
  mods = lapply(seq_len(nrow(MODS)), function(i) list(key = MODS$key[i], label = MODS$label[i], timing = MODS$timing[i], account = MODS$account[i], prespec = MODS$prespec[i], levels = as.list(MODS$levels[[i]]))))
meta$blocks <- unique(o4$dominance$block)
meta$type_levels <- o4$type_levels
meta$sesoi <- 0.2; meta$q_cut <- Q_CUT; meta$min_cell <- MIN_CELL

# ---- respondent-level columns for the explorer ---------------------------------------------------------------------------------
EXP_Y <- c("orient", "sym_isr", "fav_isr", "similar", "fav_isr_rel", "usa_ally", "fav_usa", "fav_turkey", "fav_iran", "fav_syria",
           "sh_pal", "sh_pal_strong", "sh_equal", "sh_isr", "sh_dk", "fav_isr_any", "fav_isr_ge5", "sim_hi")
EXP_M <- c(MODS$key, "m_order", "m_week")
code <- function(x) { x <- factor(x); out <- as.integer(x) - 1L; out[is.na(out)] <- NA; out }
resp <- list(arm = as.integer(d$arm) - 1L, age = d$age, type = as.integer(d$type) - 1L)
for (y in EXP_Y) resp[[y]] <- round(d[[y]], 3)
for (k in EXP_M) resp[[k]] <- code(d[[k]])
meta$explorer_mods <- lapply(EXP_M, function(k) list(key = k, label = ifelse(k %in% MODS$key, MODS$label[MODS$key == k], ifelse(k == "m_order", "Question order", "Interview week")),
  account = ifelse(k %in% MODS$key, MODS$account[MODS$key == k], "Design check"), levels = as.list(levels(factor(d[[k]])))))

# ---- balance (list form) ----------------------------------------------------------------------------------------------------------------------
bal <- lapply(seq_len(nrow(o1$balance)), function(i) { b <- o1$balance[i, ]; list(mod = b$mod, label = b$label, p = round(b$p, 4), q = round(b$q, 4), n = b$n, levels = as.list(b$levels[[1]]),
  by_arm = setNames(b$by_arm[[1]], ARM_LEVELS)) })
quality <- list(
  arm_sizes = rows(o1$arm_sizes), arm_gof_p = round(o1$arm_gof_p, 4), balance = bal, age_by_arm = rows(o1$age_by_arm), omnibus = rows(o1$omnibus),
  post_moderators = rows(o1$post_moderators), nonresponse = rows(o1$nonresponse), exposure = rows(o1$exposure), exposure_by_gov = rows(o1$exposure_by_gov), exposure_by_week = rows(o1$exposure_by_week),
  exposure_by_subdist = rows(o1$exposure_by_subdist %>% head(40)), compliance_share = round(o1$compliance_share, 4), compliance_by_arm = rows(o1$compliance_by_arm),
  order_by_arm = rows(o1$order_by_arm), order_balance_p = round(o1$order_balance_p, 4), missing_order_ids = o1$missing_order_ids, short_modules = rows(o1$short_modules))

# ---- experiment ---------------------------------------------------------------------------------------------------------------------------------------
exper <- list(
  effects = rows(o2$effects %>% transmute(y, arm, model, est, lo, hi, p, q, n, n_arm, n_ctrl, cm = ctrl_mean, cs = ctrl_sd, esd = est_sd, lsd = lo_sd, hsd = hi_sd, tost = tost_p, family)),
  omnibus = rows(o2$omnibus), pooled = rows(o2$pooled %>% transmute(y, contrast, est, lo, hi, p, esd = est_sd, lsd = lo_sd, hsd = hi_sd, n)),
  strategy = rows(o2$strategy_vs_solidarity %>% transmute(y, model, contrast, est, lo, hi, p, q, esd = est_sd, lsd = lo_sd, hsd = hi_sd, n)),
  lee = rows(o2$lee %>% transmute(y, arm, est, lo, hi, ci_lo, ci_hi, trim, resp_ctrl, resp_arm, lo_sd, hi_sd, ci_lo_sd, ci_hi_sd)),
  cace = rows(o2$cace), dose = rows(o2$dose %>% transmute(y, arm, min_sec, n_kept = n_treated_kept, est, lo, hi, p, esd = est_sd, lsd = lo_sd, hsd = hi_sd)),
  robustness = rows(o2$robustness %>% transmute(y, arm, spec, est, lo, hi, p, esd = est_sd, n)), ri = rows(o2$ri), polr = rows(o2$polr), order_main = rows(o2$order_main),
  rel_reg = rows(o2$rel_reg %>% transmute(arm, model, est, lo, hi, p, esd = est_sd)), speed_desc = rows(o2$speed_desc),
  means = rows(o5$means_by_arm %>% transmute(y, arm = as.character(arm), m, lo, hi, n)))

# ---- heterogeneity ------------------------------------------------------------------------------------------------------------------------------------
het <- list(
  tests = rows(o3$het %>% transmute(y, mod, label, account, timing, arm, stat, df, p, q, n)),
  subgroup = rows(o3$subgroup_effects %>% transmute(y, mod, level, arm, est, lo, hi, p, nl = n_level, cm = ctrl_mean, esd = est_sd)),
  means = rows(o3$group_means %>% transmute(y, mod, level, arm = as.character(arm), m, n)),
  targeted = rows(o3$targeted %>% transmute(id, y, arm, mod, label, expected, terms, diff, p = joint_p, q, n)),
  calib = rows(o3$calib))

# ---- correlates ---------------------------------------------------------------------------------------------------------------------------------------------
cor_ <- list(
  coefs = rows(o4$coefs %>% transmute(y, sample, var, label, block, level, est, lo, hi, p, n)),
  joint = rows(o4$joint %>% transmute(y, var, label, block, stat, df, p, q)),
  dominance = rows(o4$dominance %>% transmute(y, block, phi, lo = phi_lo, hi = phi_hi, share, alone, uniq = unique, total = total_explained, base = base_r2, full = full_r2)),
  accounts = rows(o4$accounts), cv = rows(o4$cv_r2),
  gradient = rows(o4$gradient %>% transmute(y, var, label, block, level, m, lo, hi, n)))

# ---- descriptives ----------------------------------------------------------------------------------------------------------------------------------------------
desc <- list(
  dist = o5$dist, fav_bins = o5$fav_bins, fav_summary = rows(o5$fav_summary), fav_pairs = rows(o5$fav_pairs),
  corr = list(labels = o5$corr$labels, matrix = unname(lapply(seq_len(nrow(o5$corr$matrix)), function(i) as.numeric(o5$corr$matrix[i, ])))),
  style = rows(o5$style), by_week = rows(o5$by_week %>% mutate(week = as.character(week), gov = as.character(gov))), by_day = rows(o5$by_day),
  nonresp_overall = rows(o5$nonresp_overall), nonresp_by = rows(o5$nonresp_by), skip_sym_fav = rows(o5$skip_sym_fav),
  typology = rows(o4$typology), typology_by_arm = rows(o4$typology_by_arm %>% mutate(arm = as.character(arm), type = as.character(type))),
  typology_by_gov = rows(o5$typology_by_gov %>% mutate(gov = as.character(gov), type = as.character(type))),
  typology_profile = rows(o4$typology_profile %>% mutate(type = as.character(type))), sample = rows(o5$sample))

# ---- codebook for the data tab -----------------------------------------------------------------------------------------------------------------------------------
rawd <- haven::read_dta("../Survey/KRG_survey.dta")
cb <- bind_rows(lapply(names(rawd), function(v) { x <- rawd[[v]]; lab <- attr(x, "label"); xv <- suppressWarnings(as.numeric(x))
  tibble(var = v, label = ifelse(is.null(lab), "", lab), n_valid = sum(!is.na(x) & !(xv < 0 & !is.na(xv))), n_missing_code = sum(xv < 0, na.rm = TRUE), n_blank = sum(is.na(x))) }))

DATA <- list(meta = meta, quality = quality, exper = exper, het = het, cor = cor_, desc = desc, scorecard = rows(sc), codebook = rows(cb), resp = resp)
js <- toJSON(DATA, auto_unbox = TRUE, na = "null", digits = 4, dataframe = "rows", null = "null")
js <- gsub("</", "<\\\\/", js, fixed = FALSE)
writeLines(js, "dashboard_data.json")
cat("dashboard_data.json:", round(nchar(js) / 1024), "KB\n")

# build dashboard.html from the data-free template (dashboard_template.html), so the code can be versioned without respondent-level data
src <- if (file.exists("dashboard_template.html")) "dashboard_template.html" else "dashboard.html"
if (file.exists(src)) {
  h <- paste(readLines(src, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  s <- regexpr("// <<DATA", h, fixed = TRUE); e <- regexpr("// DATA>>", h, fixed = TRUE)
  stopifnot(s > 0, e > s)
  h2 <- paste0(substr(h, 1, s + nchar("// <<DATA") - 1), "\nconst DATA = ", js, ";\n", substr(h, e, nchar(h)))
  writeLines(h2, "dashboard.html", useBytes = TRUE); cat("wrote dashboard.html from", src, "\n")
  # aggregate-only version: no respondent-level columns, Explorer tab and per-respondent splits switched off. Safe to share.
  DATA$resp <- NULL
  js2 <- gsub("</", "<\\\\/", toJSON(DATA, auto_unbox = TRUE, na = "null", digits = 4, dataframe = "rows", null = "null"), fixed = FALSE)
  h3 <- paste0(substr(h, 1, s + nchar("// <<DATA") - 1), "\nconst DATA = ", js2, ";\n", substr(h, e, nchar(h)))
  writeLines(h3, "dashboard_aggregate.html", useBytes = TRUE); cat("wrote dashboard_aggregate.html (", round(nchar(js2) / 1024), "KB data, no respondent-level columns )\n")
} else cat("dashboard.html not found: JSON only\n")
