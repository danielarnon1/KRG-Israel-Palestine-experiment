# 02_treatment_effects.R
# Intention-to-treat effect of each passage vs control on every outcome, with and without the pre-specified covariates,
# BH q-values inside outcome families, the strategy-vs-solidarity contrasts (E5), Lee bounds for differential non-response,
# a compliance sensitivity analysis, and robustness checks for the primary outcomes.
source("lib.R")
set.seed(20261201)
out <- list()

FAMILY <- c(orient = "Primary index",
            sym_isr = "Primary components", fav_isr = "Primary components",
            similar = "Mechanism", sim_hi = "Mechanism",
            sh_pal = "Sympathy shares", sh_pal_strong = "Sympathy shares", sh_equal = "Sympathy shares", sh_isr = "Sympathy shares", sh_dk = "Sympathy shares",
            fav_isr_any = "Israel favorability cuts", fav_isr_ge5 = "Israel favorability cuts", fav_isr_rel = "Israel favorability cuts",
            usa_ally = "Spillover", fav_usa = "Spillover", fav_turkey = "Spillover", fav_iran = "Spillover", fav_syria = "Spillover")
ykeys <- names(FAMILY)

# ---- 1. arm-by-arm ITT -------------------------------------------------------------------------
eff <- bind_rows(lapply(ykeys, function(y) bind_rows(
  fit_arms(d, y, adjust = FALSE) %>% mutate(model = "no"),
  fit_arms(d, y, adjust = TRUE)  %>% mutate(model = "cov")) %>% mutate(y = y))) %>%
  mutate(family = FAMILY[y]) %>% add_q(by = c("family", "model"))
# equivalence (TOST) against a smallest effect size of interest of +/- 0.20 control SD: p < .05 means the effect is statistically smaller than that
SESOI <- 0.20
eff <- eff %>% mutate(se_sd = se / ctrl_sd, tost_p = pmax(1 - pnorm((est_sd + SESOI) / se_sd), pnorm((est_sd - SESOI) / se_sd)))
out$effects <- eff
# omnibus: do the three passages jointly move an outcome? (robust Wald, 3 df)
out$omnibus <- bind_rows(lapply(ykeys, function(y) { dd <- d %>% filter(!is.na(.data[[y]])); m <- lm_robust(reformulate("arm", y), data = dd, se_type = "HC2")
  w <- wald_inter(m, "^arm"); tibble(y = y, stat = w["stat"], df = w["df"], p = w["p"], n = nrow(dd)) })) %>% mutate(family = FAMILY[y]) %>% add_q(by = "family")
# Israel relative to the three regional states only (the US rating is correlated with attitudes toward the passages' sources)
reg <- cbind(d$fav_turkey, d$fav_iran, d$fav_syria); d$fav_isr_rel_reg <- d$fav_isr - ifelse(rowSums(!is.na(reg)) >= 2, rowMeans(reg, na.rm = TRUE), NA)
out$rel_reg <- bind_rows(fit_arms(d, "fav_isr_rel_reg", adjust = FALSE) %>% mutate(model = "no"), fit_arms(d, "fav_isr_rel_reg", adjust = TRUE) %>% mutate(model = "cov")) %>% mutate(y = "fav_isr_rel_reg")

# any passage vs control and the two solidarity passages pooled (single coefficient each)
pooled <- bind_rows(lapply(ykeys, function(y) {
  dd <- d %>% filter(!is.na(.data[[y]])) %>% mutate(any = as.integer(arm != "Control"), sol = ifelse(arm %in% c("Religious", "Suffering"), 1L, ifelse(arm == "Control", 0L, NA)))
  one <- function(dat, v, lab) { dat <- dat %>% filter(!is.na(.data[[v]])); m <- lm_robust(reformulate(v, y), data = dat, se_type = "HC2"); ci <- confint(m)[v, ]; csd <- sd(dat[[y]][dat$arm == "Control"])
    tibble(contrast = lab, y = y, est = unname(coef(m)[v]), lo = ci[1], hi = ci[2], p = unname(m$p.value[v]), est_sd = est / csd, lo_sd = lo / csd, hi_sd = hi / csd, n = nrow(dat)) }
  bind_rows(one(dd, "any", "Any passage vs control"), one(dd, "sol", "Religious + Suffering pooled vs control"))
}))
out$pooled <- pooled

# ---- 2. strategy vs solidarity (E5) -------------------------------------------------------------
# Passages push in opposite directions on the orientation outcomes (strategic toward Israel, solidarity toward Palestinians),
# so "equal strength" is b_strategic + b_solidarity = 0. A positive sum means strategy is stronger, a negative sum means solidarity is.
contr <- list(
  "Strategic vs Suffering (b_S + b_Su)"          = c(Strategic = 1, Suffering = 1),
  "Strategic vs Religious (b_S + b_R)"           = c(Strategic = 1, Religious = 1),
  "Strategic vs both solidarity passages"        = c(Strategic = 1, Religious = .5, Suffering = .5),
  "Religious vs Suffering (b_R - b_Su)"          = c(Religious = 1, Suffering = -1))
strat <- bind_rows(lapply(c("orient", "sym_isr", "fav_isr", "sh_pal", "sh_isr", "fav_isr_any", "fav_isr_rel"), function(y)
  bind_rows(lapply(names(contr), function(nmz) bind_rows(
    wald_contrast(d, y, contr[[nmz]], adjust = FALSE) %>% mutate(model = "no"),
    wald_contrast(d, y, contr[[nmz]], adjust = TRUE)  %>% mutate(model = "cov")) %>% mutate(contrast = nmz, y = y))))) %>%
  add_q(by = c("model", "y"))
out$strategy_vs_solidarity <- strat

# ---- 3. Lee bounds -----------------------------------------------------------------------------
lee_y <- c("orient", "sym_isr", "fav_isr", "similar", "usa_ally", "fav_isr_any")
lee <- bind_rows(lapply(lee_y, function(y) bind_rows(lapply(TREAT, function(a) lee_bounds(d, y, a)))))
lee <- lee %>% left_join(out$effects %>% filter(model == "no") %>% select(y, arm, est, ctrl_sd), by = c("y", "arm")) %>%
  mutate(lo_sd = lo / ctrl_sd, hi_sd = hi / ctrl_sd, ci_lo_sd = ci_lo / ctrl_sd, ci_hi_sd = ci_hi / ctrl_sd)
out$lee <- lee

# ---- 4. compliance sensitivity ---------------------------------------------------------------------
# Time on the passage screen is post-treatment. If only respondents with >= 3 s actually received the passage
# (one-sided non-compliance, since control cannot get it) and the passage did nothing to the rest, the effect on those who
# received it is ITT / compliance rate. This is a scaling, not an estimate: it rests on the exclusion restriction.
cr <- d %>% filter(treated == 1) %>% group_by(arm) %>% summarise(rate = mean(treat_sec >= 3), .groups = "drop")
out$cace <- eff %>% filter(model == "no", y %in% c("orient", "sym_isr", "fav_isr", "similar")) %>%
  left_join(cr, by = "arm") %>% mutate(cace = est / rate, cace_lo = lo / rate, cace_hi = hi / rate, cace_sd = est_sd / rate) %>%
  select(y, arm, rate, est, cace, cace_lo, cace_hi, cace_sd)
# descriptive only: outcomes among treated who were read to quickly vs slowly (reading speed is NOT randomized)
sp <- d %>% filter(treated == 1) %>% mutate(speed = ifelse(treat_sec >= 3, "3 s or more", "Under 3 s"))
out$speed_desc <- bind_rows(lapply(c("sym_isr", "fav_isr", "similar"), function(y) sp %>% filter(!is.na(.data[[y]])) %>% group_by(arm, speed) %>%
  summarise(y = y, mean = mean(.data[[y]]), n = n(), .groups = "drop")))

# effect among the treated whose recorded time on the passage screen was long enough (all controls kept). Reading speed differs by
# place and interviewer, so this is a descriptive dose check, not an experiment.
dose <- bind_rows(lapply(c(0, 3, 5, 10), function(th) {
  dd <- d %>% filter(arm == "Control" | treat_sec >= th)
  bind_rows(lapply(c("orient", "sym_isr", "fav_isr", "similar", "fav_isr_any", "sh_pal_strong"), function(y)
    fit_arms(dd, y) %>% mutate(y = y, min_sec = th, n_treated_kept = sum(dd$arm != "Control"))))
}))
out$dose <- dose

# ---- 5. robustness for the primary outcomes -------------------------------------------------------
rob_y <- c("orient", "sym_isr", "fav_isr", "similar")
all_pre <- MODS %>% filter(timing == "pre", key %in% c("m_belong", "m_kurdid", "m_prayer", "m_educ", "m_polint", "m_gov", "m_party", "m_trust", "m_threat")) %>% pull(key)
fit_all <- function(y) {
  dd <- d %>% filter(!is.na(.data[[y]])); for (v in c(all_pre, "m_anfal")) if (anyNA(dd[[v]])) { dd[[v]] <- addNA(dd[[v]]); levels(dd[[v]])[is.na(levels(dd[[v]]))] <- "Missing" }
  dd$age_c <- dd$age
  m <- lm_robust(reformulate(c("arm", "age_c", all_pre, "m_anfal"), y), data = dd, se_type = "HC2"); ci <- confint(m); k <- paste0("arm", TREAT); csd <- sd(dd[[y]][dd$arm == "Control"])
  tibble(arm = TREAT, y = y, est = coef(m)[k], lo = ci[k, 1], hi = ci[k, 2], p = m$p.value[k], est_sd = est / csd, n = nrow(dd), spec = "All pre-treatment covariates incl. belonging")
}
ri_p <- function(y, a, B = 4000) {            # randomization-inference p for the unadjusted difference in means
  dd <- d %>% filter(!is.na(.data[[y]]), arm %in% c("Control", a)); z <- dd$arm == a; obs <- mean(dd[[y]][z]) - mean(dd[[y]][!z])
  sims <- replicate(B, { zz <- sample(z); mean(dd[[y]][zz]) - mean(dd[[y]][!zz]) }); mean(abs(sims) >= abs(obs) - 1e-12)
}
polr_p <- function(y, a) {
  dd <- d %>% filter(!is.na(.data[[y]]), arm %in% c("Control", a)); dd$yy <- factor(dd[[y]], ordered = TRUE); dd$z <- as.integer(dd$arm == a)
  m <- tryCatch(MASS::polr(yy ~ z, data = dd, Hess = TRUE), error = function(e) NULL); if (is.null(m)) return(tibble(or = NA, p_polr = NA))
  s <- summary(m)$coefficients["z", ]; tibble(or = exp(s["Value"]), p_polr = 2 * pnorm(-abs(s["t value"])))
}
rob <- bind_rows(lapply(rob_y, function(y) bind_rows(
  out$effects %>% filter(y == !!y, model == "no") %>% transmute(arm, y, est, lo, hi, p, est_sd, n, spec = "Baseline: no controls, HC2"),
  out$effects %>% filter(y == !!y, model == "cov") %>% transmute(arm, y, est, lo, hi, p, est_sd, n, spec = "Pre-specified covariates, HC2"),
  fit_arms(d, y, adjust = TRUE, cluster = "subdist") %>% transmute(arm, y, est, lo, hi, p, est_sd, n, spec = "Pre-specified covariates, clustered by sub-district (CR2)"),
  fit_all(y)))) %>% bind_rows(
  bind_rows(lapply(TREAT, function(a) { r <- fit_arms(d %>% mutate(orient = orient_both), "orient") %>% filter(arm == a); r %>% transmute(arm, y = "orient", est, lo, hi, p, est_sd, n, spec = "Index only where both items answered") })))
out$robustness <- rob
out$ri <- bind_rows(lapply(rob_y, function(yv) { pv <- sapply(TREAT, function(a) ri_p(yv, a)); tibble(y = yv, arm = TREAT, p_ri = unname(pv)) }))
out$polr <- bind_rows(lapply(c("sym_isr", "fav_isr", "similar"), function(y) bind_rows(lapply(TREAT, function(a) polr_p(y, a) %>% mutate(y = y, arm = a)))))

# ---- 6. does question order matter? -----------------------------------------------------------
ord <- bind_rows(lapply(c("sym_isr", "fav_isr", "similar"), function(y) {
  dd <- d %>% filter(!is.na(.data[[y]]), !is.na(m_order)); m <- lm_robust(reformulate("m_order", y), data = dd, se_type = "HC2")
  tibble(y = y, effect_similarity_first = unname(coef(m)["m_orderSimilarity first"]), p = unname(m$p.value["m_orderSimilarity first"]), n = nrow(dd), sd = sd(dd[[y]]))
}))
out$order_main <- ord

saveRDS(out, "out02_effects.rds")
print_eff <- function(m = "no") eff %>% filter(model == m, y %in% c("orient", "sym_isr", "fav_isr", "similar", "sh_pal", "sh_isr", "sh_pal_strong", "fav_isr_any", "fav_isr_ge5", "fav_isr_rel", "usa_ally")) %>%
  transmute(y, arm, n, ctrl = round(ctrl_mean, 3), est = round(est, 3), lo = round(lo, 3), hi = round(hi, 3), est_sd = round(est_sd, 3), p = round(p, 4), q = round(q, 3))
cat("== ITT, no controls\n"); print(as.data.frame(print_eff("no")), row.names = FALSE)
cat("\n== ITT, covariates\n"); print(as.data.frame(print_eff("cov") %>% filter(y %in% c("orient", "sym_isr", "fav_isr", "similar"))), row.names = FALSE)
cat("\n== pooled\n"); print(as.data.frame(out$pooled %>% filter(y %in% c("orient", "sym_isr", "fav_isr", "similar")) %>% mutate(across(where(is.numeric), ~ round(.x, 3)))), row.names = FALSE)
cat("\n== strategy vs solidarity (no controls)\n"); print(as.data.frame(strat %>% filter(model == "no", y %in% c("orient", "sym_isr", "fav_isr")) %>% transmute(y, contrast, est = round(est, 3), est_sd = round(est_sd, 3), p = round(p, 4), q = round(q, 3))), row.names = FALSE)
cat("\n== Lee bounds\n"); print(as.data.frame(lee %>% transmute(y, arm, est = round(est, 3), lo = round(lo, 3), hi = round(hi, 3), trim = round(trim, 3))), row.names = FALSE)
cat("\n== robustness\n"); print(as.data.frame(rob %>% filter(y == "orient") %>% transmute(arm, spec, est_sd = round(est_sd, 3), p = round(p, 4))), row.names = FALSE)
cat("\n== RI\n"); print(as.data.frame(out$ri), row.names = FALSE); cat("\n== polr\n"); print(as.data.frame(out$polr %>% mutate(across(where(is.numeric), ~ round(.x, 4)))), row.names = FALSE)
cat("\n== order\n"); print(as.data.frame(ord), row.names = FALSE)
