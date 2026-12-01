# 04_correlates.R
# What goes with Kurdish attitudes toward Israelis and Palestinians? Observational, so descriptive.
#   (a) adjusted associations: every predictor entered jointly, in the control arm only (the PAP's primary sample, untouched by any
#       passage) and in all respondents with arm fixed effects (more precise; the passages barely move outcomes, see 02)
#   (b) bivariate gradients: mean outcome at each level of each predictor
#   (c) block dominance (Shapley / LMG share of explained variance) comparing the accounts: shared suffering, religious solidarity,
#       strategic calculation, Kurdish identity, grievance, politics, Iran war exposure, demographics, with cluster-bootstrap standard errors (interval = estimate ± 1.96 SE, floored at 0)
#   (d) cross-validated R2: how much can these variables predict at all?
#   (e) a rule-based typology of respondents (firmly pro-Palestinian ... pro-Israeli)
# SEs are clustered on sub-district (CR2). Outcomes are expressed in control-group SDs unless stated.
source("lib.R")
set.seed(20261201)
out <- list()

COR_Y <- c("orient", "sym_isr", "fav_isr", "fav_isr_any", "fav_isr_rel", "similar", "sh_pal_strong")
BLOCKS <- list(
  "Shared suffering"          = c("m_anfal", "m_arab"),
  "Religious solidarity"      = c("m_prayer"),
  "Strategic calculation"     = c("m_threat", "m_trust", "m_contact", "m_usaally"),
  "Kurdish national identity" = c("m_kurdid", "m_iraqid", "m_belong"),
  "Grievance and treatment"   = c("m_discrim", "m_fair"),
  "Politics and information"  = c("m_party", "m_voted", "m_polint", "m_socmed", "m_intlnews"),
  "Iran war exposure"         = c("m_war_life", "m_war_econ"),
  "Demographics and place"    = c("m_age", "m_educ", "m_income", "m_gov", "m_center"))
PRED <- unlist(BLOCKS, use.names = FALSE)
REFS <- c(m_threat = "Iraqi government, militias or extremists")

dd <- d
for (v in PRED) {                                   # missing answers get their own level (PAP rule); not shown in plots
  x <- dd[[v]]; if (anyNA(x)) { x <- addNA(x); levels(x)[is.na(levels(x))] <- "Missing" }
  if (v %in% names(REFS)) x <- relevel(x, REFS[[v]])
  dd[[v]] <- x
}
for (k in COR_Y) { m <- mean(d[[k]][d$arm == "Control"], na.rm = TRUE); s <- sd(d[[k]][d$arm == "Control"], na.rm = TRUE); dd[[paste0(k, "_z")]] <- (d[[k]] - m) / s }
dd$subdist <- factor(dd$subdist)

lab_of <- function(v) MODS$label[match(v, MODS$key)]
acct_of <- function(v) { b <- names(BLOCKS)[sapply(BLOCKS, function(z) v %in% z)]; if (length(b)) b else NA }

# ---- (a) adjusted associations ---------------------------------------------------------------------
fit_cor <- function(y, sample = c("all", "control")) {
  sample <- match.arg(sample); s <- if (sample == "control") dd %>% filter(arm == "Control") else dd
  s <- s %>% filter(!is.na(.data[[paste0(y, "_z")]]))
  rhs <- c(if (sample == "all") "arm", PRED)
  f <- reformulate(rhs, paste0(y, "_z"))
  m <- tryCatch(lm_robust(f, data = s, clusters = s$subdist, se_type = "CR2"), error = function(e) lm_robust(f, data = s, se_type = "HC2"))
  ci <- tryCatch(confint(m), error = function(e) cbind(coef(m) - 1.96 * m$std.error, coef(m) + 1.96 * m$std.error))
  tibble(term = names(coef(m)), est = unname(coef(m)), se = unname(m$std.error), lo = ci[, 1], hi = ci[, 2], p = unname(m$p.value), n = nrow(s), y = y, sample = sample)
}
coefs <- bind_rows(lapply(COR_Y, function(y) bind_rows(fit_cor(y, "all"), fit_cor(y, "control"))))
coefs <- coefs %>% filter(term != "(Intercept)", !grepl("^arm", term)) %>% rowwise() %>%
  mutate(var = PRED[which(startsWith(term, PRED))[1]], level = sub(paste0("^", var), "", term)) %>% ungroup() %>%
  filter(level != "Missing") %>% mutate(label = lab_of(var), block = sapply(var, acct_of))
out$coefs <- coefs

# joint Wald p for each predictor (all of its dummies together), from the all-respondent model
joint <- bind_rows(lapply(COR_Y, function(y) {
  s <- dd %>% filter(!is.na(.data[[paste0(y, "_z")]])); m <- tryCatch(lm_robust(reformulate(c("arm", PRED), paste0(y, "_z")), data = s, clusters = s$subdist, se_type = "CR2"), error = function(e) lm_robust(reformulate(c("arm", PRED), paste0(y, "_z")), data = s, se_type = "HC2"))
  bind_rows(lapply(PRED, function(v) {
    w <- wald_inter(m, paste0("^", v, "(?!Missing$)")); tibble(y = y, var = v, label = lab_of(v), block = acct_of(v), stat = w["stat"], df = w["df"], p = w["p"])
  }))
})) %>% group_by(y) %>% mutate(q = p.adjust(p, "BH")) %>% ungroup()
out$joint <- joint

# ---- (b) bivariate gradients ------------------------------------------------------------------------------
grad <- bind_rows(lapply(c("orient", "fav_isr", "fav_isr_any", "sym_isr", "sh_pal_strong", "similar"), function(y) bind_rows(lapply(PRED, function(v) {
  s <- d %>% filter(!is.na(.data[[y]]), !is.na(.data[[v]]))
  s %>% group_by(level = as.character(.data[[v]])) %>% summarise(m = mean(.data[[y]]), sd = sd(.data[[y]]), n = n(), .groups = "drop") %>%
    mutate(se = sd / sqrt(n), lo = m - 1.96 * se, hi = m + 1.96 * se, y = y, var = v, label = lab_of(v), block = acct_of(v))
}))))
out$gradient <- grad

# ---- (c) block dominance -----------------------------------------------------------------------------------
mm <- function(v) { x <- model.matrix(reformulate(v, intercept = FALSE), data = dd); x[, colnames(x)[colSums(x) > 0 | TRUE], drop = FALSE] }
design_blocks <- lapply(BLOCKS, function(vs) { M <- model.matrix(reformulate(vs), data = dd)[, -1, drop = FALSE]; M[, apply(M, 2, sd) > 0, drop = FALSE] })
base_M <- model.matrix(~ arm, data = dd)                 # intercept + arm dummies (the fixed base in every model)
bnames <- names(BLOCKS); nb <- length(bnames)
subsets <- as.matrix(expand.grid(rep(list(0:1), nb))); colnames(subsets) <- bnames
sub_key <- apply(subsets, 1, paste, collapse = "")
shap_w <- function(k) factorial(k) * factorial(nb - k - 1) / factorial(nb)

lmg <- function(y, w = NULL, rows = NULL) {
  ok <- !is.na(y); if (!is.null(rows)) { w0 <- rep(0, length(y)); w0[rows$i] <- rows$w; w <- w0 } ; if (is.null(w)) w <- rep(1, length(y)); w[!ok] <- 0
  y0 <- ifelse(ok, y, 0); X <- cbind(base_M, do.call(cbind, design_blocks)); cn <- ncol(base_M)
  col_block <- c(rep(0, cn), rep(seq_len(nb), sapply(design_blocks, ncol)))
  sw <- sqrt(w); Xw <- X * sw; yw <- y0 * sw; XtX <- crossprod(Xw); Xty <- crossprod(Xw, yw); yty <- sum(yw^2)
  ybar <- sum(w * y0) / sum(w); tss <- yty - sum(w) * ybar^2
  r2 <- numeric(nrow(subsets))
  for (i in seq_len(nrow(subsets))) {
    idx <- which(col_block == 0 | (col_block > 0 & subsets[i, pmax(col_block, 1)] == 1))
    b <- tryCatch(solve(XtX[idx, idx], Xty[idx]), error = function(e) MASS::ginv(XtX[idx, idx]) %*% Xty[idx])
    r2[i] <- 1 - (yty - sum(b * Xty[idx])) / tss
  }
  names(r2) <- sub_key
  base <- r2[paste(rep(0, nb), collapse = "")]; full <- r2[paste(rep(1, nb), collapse = "")]
  phi <- sapply(seq_len(nb), function(b) { s <- 0
    for (i in which(subsets[, b] == 0)) { j <- subsets[i, ]; j[b] <- 1; s <- s + shap_w(sum(subsets[i, ])) * (r2[paste(j, collapse = "")] - r2[i]) }; s })
  # standalone (block added to the arm-only base) and unique (block dropped from the full model)
  alone <- sapply(seq_len(nb), function(b) { j <- rep(0, nb); j[b] <- 1; r2[paste(j, collapse = "")] - base })
  uniq  <- sapply(seq_len(nb), function(b) { j <- rep(1, nb); j[b] <- 0; full - r2[paste(j, collapse = "")] })
  tibble(block = bnames, phi = phi, alone = alone, unique = uniq, base_r2 = base, full_r2 = full)
}
cl <- split(seq_len(nrow(dd)), dd$subdist); B <- 150
dom <- bind_rows(lapply(COR_Y, function(y) {
  pt <- lmg(dd[[paste0(y, "_z")]]) %>% mutate(y = y)
  bs <- replicate(B, { pick <- sample(names(cl), length(cl), TRUE); ii <- unlist(cl[pick]); tb <- table(ii); lmg(dd[[paste0(y, "_z")]], rows = list(i = as.integer(names(tb)), w = as.numeric(tb)))$phi })
  se_b <- apply(bs, 1, sd); pt$phi_lo <- pmax(0, pt$phi - 1.96 * se_b); pt$phi_hi <- pt$phi + 1.96 * se_b; pt$phi_se <- se_b; pt
}))
dom <- dom %>% group_by(y) %>% mutate(share = phi / sum(phi), total_explained = sum(phi)) %>% ungroup()
out$dominance <- dom
# accounts: solidarity (suffering + religion) vs strategy
acc <- dom %>% mutate(account = case_when(block %in% c("Shared suffering", "Religious solidarity") ~ "Solidarity (suffering + religion)",
                                          block == "Strategic calculation" ~ "Strategic calculation", TRUE ~ "Other")) %>%
  group_by(y, account) %>% summarise(phi = sum(phi), .groups = "drop"); out$accounts <- acc

# ---- (d) cross-validated R2 ----------------------------------------------------------------------------------------------
cv_r2 <- function(y, vars, k = 10) {
  s <- dd %>% filter(!is.na(.data[[y]])); fold <- sample(rep(seq_len(k), length.out = nrow(s))); pred <- rep(NA_real_, nrow(s))
  for (i in seq_len(k)) { tr <- s[fold != i, ]; te <- s[fold == i, ]; for (v in vars) if (is.factor(te[[v]])) te[[v]] <- factor(te[[v]], levels(tr[[v]]))
    m <- lm(reformulate(vars, y), data = tr); pred[fold == i] <- predict(m, te) }
  1 - sum((s[[y]] - pred)^2, na.rm = TRUE) / sum((s[[y]] - mean(s[[y]]))^2)
}
cvr <- bind_rows(lapply(COR_Y, function(y) tibble(y = y, arm_only = cv_r2(paste0(y, "_z"), "arm"), all_predictors = cv_r2(paste0(y, "_z"), c("arm", PRED)),
  solidarity = cv_r2(paste0(y, "_z"), c("arm", unlist(BLOCKS[c("Shared suffering", "Religious solidarity")]))), strategic = cv_r2(paste0(y, "_z"), c("arm", BLOCKS[["Strategic calculation"]])))))
out$cv_r2 <- cvr

# ---- (e) typology ------------------------------------------------------------------------------------------------------------
tp <- d %>% mutate(type = case_when(
  is.na(sym_isr) ~ "No sympathy answer",
  sym_isr >= 1 ~ "More sympathetic to Israelis",
  sym_isr == 0 ~ "Equally sympathetic to both",
  sym_isr <= -1 & !is.na(fav_isr) & fav_isr >= 5 ~ "Pro-Palestinian, neutral or warm toward Israel",
  sym_isr <= -1 & !is.na(fav_isr) & fav_isr > 0 ~ "Pro-Palestinian, a little warmth toward Israel",
  sym_isr <= -1 & !is.na(fav_isr) & fav_isr == 0 ~ "Pro-Palestinian, no warmth toward Israel",
  TRUE ~ "Pro-Palestinian, no Israel rating"))
TYPE_LV <- c("Pro-Palestinian, no warmth toward Israel", "Pro-Palestinian, a little warmth toward Israel", "Pro-Palestinian, neutral or warm toward Israel",
             "Pro-Palestinian, no Israel rating", "Equally sympathetic to both", "More sympathetic to Israelis", "No sympathy answer")
tp$type <- factor(tp$type, TYPE_LV); out$type_levels <- TYPE_LV
out$typology <- tp %>% group_by(type) %>% summarise(n = n(), share = n() / nrow(tp), .groups = "drop") %>% mutate(share = pct(share))
out$typology_by_arm <- tp %>% count(arm, type) %>% group_by(arm) %>% mutate(share = pct(n / sum(n))) %>% ungroup()
out$typology_profile <- bind_rows(lapply(PRED, function(v) tp %>% filter(!is.na(.data[[v]])) %>% count(level = as.character(.data[[v]]), type) %>% group_by(level) %>% mutate(share = pct(n / sum(n)), n_level = sum(n)) %>% ungroup() %>% mutate(var = v, label = lab_of(v))))
saveRDS(tp %>% select(id, type), "typology.rds")

saveRDS(out, "out04_correlates.rds")
cat("== block dominance (share of explained variance; total R2 above arm-only)\n")
print(as.data.frame(dom %>% filter(y %in% c("orient", "fav_isr", "sym_isr", "similar")) %>% transmute(y, block, phi = round(phi, 4), lo = round(phi_lo, 4), hi = round(phi_hi, 4), share = round(share, 3), alone = round(alone, 4), unique = round(unique, 4), total = round(total_explained, 3))), row.names = FALSE)
cat("\n== cross-validated R2\n"); print(as.data.frame(cvr %>% mutate(across(where(is.numeric), ~ round(.x, 3)))), row.names = FALSE)
cat("\n== accounts\n"); print(as.data.frame(acc %>% filter(y %in% c("orient", "fav_isr", "sym_isr", "similar")) %>% mutate(phi = round(phi, 4))), row.names = FALSE)
cat("\n== predictors with joint q < .10 (orient)\n"); print(as.data.frame(joint %>% filter(y == "orient", q < .10) %>% transmute(label, block, p = round(p, 4), q = round(q, 3))), row.names = FALSE)
for (y in c("fav_isr", "sym_isr", "similar")) { cat("\n==", y, "\n"); print(as.data.frame(joint %>% filter(y == !!y, q < .10) %>% transmute(label, block, p = round(p, 4), q = round(q, 3))), row.names = FALSE) }
cat("\n== typology\n"); print(as.data.frame(out$typology), row.names = FALSE)
