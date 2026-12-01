# 01_randomization_and_quality.R
# Does the experiment look like an experiment? Checks run before any treatment effect is estimated:
#   (a) arm sizes and covariate balance, (b) whether the arms move the "post" moderators we plan to use,
#   (c) differential item non-response by arm, (d) exposure to the passage (time on screen), (e) question-order balance.
source("lib.R")
out <- list()

# ---- (a) arm sizes and balance ------------------------------------------------------------
tb <- table(d$arm)
out$arm_sizes <- tibble(arm = names(tb), n = as.integer(tb), share = pct(as.numeric(tb) / sum(tb)))
out$arm_gof_p <- chisq.test(tb)$p.value

bal_vars <- MODS %>% filter(timing == "pre") %>% pull(key)
bal <- bind_rows(lapply(c(bal_vars, "m_week", "m_order"), function(v) {
  x <- d[[v]]; ok <- !is.na(x); t2 <- table(x[ok], d$arm[ok])
  lab <- if (v %in% MODS$key) MODS$label[MODS$key == v] else if (v == "m_week") "Interview week" else "Question order"
  tibble(mod = v, label = lab, p = suppressWarnings(chisq.test(t2)$p.value), n = sum(ok),
         levels = list(rownames(t2)), by_arm = list(lapply(ARM_LEVELS, function(a) pct(t2[, a] / sum(t2[, a])))))
})) %>% mutate(q = p.adjust(p, "BH"))
# age as a continuous variable (not in the factor list)
age_p <- summary(aov(age ~ arm, data = d))[[1]][["Pr(>F)"]][1]
out$balance <- bal
out$age_by_arm <- tibble(arm = ARM_LEVELS, mean_age = as.numeric(tapply(d$age, d$arm, mean)), p_anova = age_p)

# omnibus: do pre-treatment covariates jointly predict being treated, or each arm vs control?
dd <- prep_covars_(d %>% mutate(m_week = m_week)); cv <- c("age", bal_vars)
for (v in setdiff(cv, "age")) if (is.factor(dd[[v]]) && anyNA(dd[[v]])) { dd[[v]] <- addNA(dd[[v]]); levels(dd[[v]])[is.na(levels(dd[[v]]))] <- "Missing" }
f_full <- reformulate(cv, "treated")
omni <- lm(f_full, data = dd); omni0 <- lm(treated ~ 1, data = dd)
out$omnibus <- tibble(test = "Any pre-treatment covariate predicts being treated (F)", p = anova(omni0, omni)$`Pr(>F)`[2], df = anova(omni0, omni)$Df[2], n = nrow(dd))
for (a in TREAT) {
  s <- dd %>% filter(arm %in% c("Control", a)) %>% mutate(z = as.integer(arm == a))
  m1 <- lm(reformulate(cv, "z"), data = s); m0 <- lm(z ~ 1, data = s)
  out$omnibus <- bind_rows(out$omnibus, tibble(test = paste0(a, " vs control (F)"), p = anova(m0, m1)$`Pr(>F)`[2], df = anova(m0, m1)$Df[2], n = nrow(s)))
}

# ---- (b) do the passages change moderators measured after them? --------------------------------
post_keys <- MODS %>% filter(timing == "post") %>% pull(key)
post_num  <- c(m_anfal = "x_anfal", m_arab = "x_arab", m_war_life = "x_iran", m_war_econ = "x_iraneco", m_usaally = "usa_ally")
post <- bind_rows(lapply(names(post_num), function(k) {
  v <- post_num[[k]]; s <- d %>% filter(!is.na(.data[[v]]))
  m <- lm_robust(reformulate("arm", v), data = s, se_type = "HC2")
  w <- wald_inter(m, "^arm")
  r <- tibble(mod = k, label = MODS$label[MODS$key == k], measure = v, n = nrow(s), joint_p = w["p"])
  for (a in TREAT) r[[paste0("b_", a)]] <- unname(coef(m)[paste0("arm", a)])
  r$ctrl_mean <- mean(s[[v]][s$arm == "Control"]); r
})) %>% mutate(q = p.adjust(joint_p, "BH"))
out$post_moderators <- post

# ---- (c) item non-response by arm -----------------------------------------------------------
items <- tribble(~item, ~label, ~dkvar, ~refvar,
  "sym",  "Sympathy, Israelis vs Palestinians", "dk_sym", "ref_sym",
  "favi", "Favorability of Israel",            NA,        "ref_fav_isr",
  "sim",  "Kurd-Palestinian similarity",        "dk_sim", "ref_sim",
  "usa",  "The US is a good ally",              "dk_usa", NA)
# non-response = outcome missing (don't know, no answer or refused)
miss_def <- list(sym = "sym_isr", favi = "fav_isr", sim = "similar", usa = "usa_ally")
nr <- bind_rows(lapply(names(miss_def), function(k) {
  y <- miss_def[[k]]; z <- as.integer(is.na(d[[y]]))
  m <- lm_robust(z ~ arm, data = d %>% mutate(z = z), se_type = "HC2")
  w <- wald_inter(m, "^arm")
  tibble(item = k, label = items$label[items$item == k], ctrl = pct(mean(z[d$arm == "Control"])),
         Strategic = pct(mean(z[d$arm == "Strategic"])), Religious = pct(mean(z[d$arm == "Religious"])), Suffering = pct(mean(z[d$arm == "Suffering"])),
         p_joint = w["p"], p_S = unname(m$p.value["armStrategic"]), p_R = unname(m$p.value["armReligious"]), p_Su = unname(m$p.value["armSuffering"]),
         p_any_vs_ctrl = { zz <- z; t <- lm_robust(zz ~ treated, data = d %>% mutate(zz = z), se_type = "HC2"); unname(t$p.value["treated"]) })
}))
out$nonresponse <- nr

# ---- (d) exposure to the passage --------------------------------------------------------------
tr <- d %>% filter(treated == 1)
out$exposure <- tr %>% group_by(arm) %>% summarise(n = n(), mean = mean(treat_sec), median = median(treat_sec), p10 = quantile(treat_sec, .1),
  p25 = quantile(treat_sec, .25), p75 = quantile(treat_sec, .75), under3 = mean(treat_sec < 3), under5 = mean(treat_sec < 5), over30 = mean(treat_sec > 30), .groups = "drop")
out$exposure_by_gov  <- tr %>% group_by(gov) %>% summarise(n = n(), median = median(treat_sec), under3 = mean(treat_sec < 3), .groups = "drop")
out$exposure_by_week <- tr %>% group_by(week) %>% summarise(n = n(), median = median(treat_sec), under3 = mean(treat_sec < 3), .groups = "drop")
sdx <- tr %>% group_by(subdist) %>% summarise(n = n(), median = median(treat_sec), under3 = mean(treat_sec < 3), .groups = "drop") %>% filter(n >= 15) %>% arrange(desc(under3))
out$exposure_by_subdist <- sdx
# who is read to quickly? (descriptive; time on screen is post-treatment, so never a moderator of causal effects)
mfast <- lm_robust(I(treat_sec < 3) ~ gov + week + m_age + m_educ + m_prayer + arm, data = prep_covars_(tr), se_type = "HC2")
out$fast_reader_model <- broom::tidy(mfast) %>% transmute(term, est = estimate, se = std.error, p = p.value)
# share of treated whose recorded time is long enough to read the passage aloud (>= 3 s)
out$compliance_share <- mean(tr$treat_sec >= 3)
out$compliance_by_arm <- tr %>% group_by(arm) %>% summarise(share_3s = mean(treat_sec >= 3), share_5s = mean(treat_sec >= 5), .groups = "drop")

# ---- (e) question order -----------------------------------------------------------------------
out$order_by_arm <- tibble(arm = ARM_LEVELS, share_similarity_first = as.numeric(tapply(d$q_order == "Similarity first", d$arm, mean, na.rm = TRUE)))
out$order_balance_p <- suppressWarnings(chisq.test(table(d$q_order, d$arm))$p.value)
out$missing_order_ids <- sum(is.na(d$q_order))
out$short_modules <- tibble(neg_dur = sum(d$m6_sec < 0, na.rm = TRUE), under30 = sum(d$m6_sec < 30, na.rm = TRUE), median_dur = median(d$m6_sec, na.rm = TRUE))

saveRDS(out, "out01_randomization.rds")
cat("arm GOF p =", round(out$arm_gof_p, 3), "\n"); print(out$omnibus)
cat("\nbalance (smallest p):\n"); print(bal %>% arrange(p) %>% select(label, p, q) %>% head(8))
cat("\npost-treatment moderators:\n"); print(out$post_moderators %>% select(label, ctrl_mean, b_Strategic, b_Religious, b_Suffering, joint_p, q))
cat("\nnon-response by arm (% missing):\n"); print(out$nonresponse %>% select(-label))
cat("\nexposure:\n"); print(out$exposure); print(out$exposure_by_gov); print(out$exposure_by_week)
cat("\nfastest sub-districts:\n"); print(head(sdx, 8)); cat("\nslowest:\n"); print(tail(sdx, 5))
cat("\nwho is fast:\n"); print(out$fast_reader_model %>% mutate(across(c(est, se, p), ~ round(.x, 3))))
cat("\ncompliance (>=3s):", round(out$compliance_share, 3), "\n"); print(out$compliance_by_arm)
cat("\norder:\n"); print(out$order_by_arm); cat("p =", out$order_balance_p, " missing order ids:", out$missing_order_ids, "\n"); print(out$short_modules)
