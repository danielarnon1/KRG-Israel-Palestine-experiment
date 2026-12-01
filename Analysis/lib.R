# lib.R — estimation helpers shared by scripts 01-08. source("lib.R") after 00_prepare.R has written krg_analysis.rds.
#
#   fit_arms()      ITT effect of each passage vs control: OLS, HC2 SEs (PAP), optionally with the pre-specified covariates
#   het_test()      outcome ~ arm * moderator, joint robust Wald test of all arm x moderator terms (same method as the Genocide
#                   Perceptions and Civilian Witnessing analyses); a moderator level enters only if every arm has >= MIN_CELL there
#   lee_bounds()    Lee (2009) trimming bounds for differential non-response
#   wald_contrast() robust test of a linear combination of arm effects

suppressMessages({ library(dplyr); library(tidyr); library(tibble); library(estimatr); library(jsonlite); library(MASS) })
select <- dplyr::select

X <- readRDS("krg_analysis.rds")
d <- X$d; OUTCOMES <- X$OUTCOMES; MODS <- X$MODS; COVARS <- X$COVARS
ARM_LEVELS <- X$ARM_LEVELS; ARM_LABELS <- X$ARM_LABELS; ARM_TEXT <- X$ARM_TEXT
TREAT <- ARM_LEVELS[-1]
MIN_CELL <- 20          # heterogeneity: every arm must have >= 20 respondents in a moderator level for that level to enter
Q_CUT    <- 0.10        # BH q-value threshold used to flag results
d$arm <- relevel(factor(d$arm), "Control")

pct  <- function(x, k = 1) round(100 * x, k)
rnd  <- function(x, k = 4) round(x, k)

# ---------------------------------------------------------------- treatment effects
# Returns one row per passage. adjust = TRUE adds the pre-specified covariates (missing handled as in the PAP).
# cluster = NULL gives HC2; cluster = "subdist" gives CR2 clustered on sub-district.
fit_arms <- function(dat, y, adjust = FALSE, cluster = NULL, data_name = NULL) {
  dd <- dat %>% filter(!is.na(.data[[y]]))
  rhs <- "arm"
  if (adjust) { dd <- prep_covars_(dd); rhs <- c("arm", cov_terms_(dd)) }
  f <- reformulate(rhs, y)
  m <- if (is.null(cluster)) lm_robust(f, data = dd, se_type = "HC2")
       else lm_robust(f, data = dd, se_type = "CR2", clusters = dd[[cluster]])
  ci <- confint(m); k <- match(paste0("arm", TREAT), names(coef(m)))
  csd <- sd(dd[[y]][dd$arm == "Control"]); cm <- mean(dd[[y]][dd$arm == "Control"])
  tibble(arm = TREAT, est = unname(coef(m)[k]), se = unname(m$std.error[k]), lo = ci[k, 1], hi = ci[k, 2],
         p = unname(m$p.value[k]), n = nrow(dd), n_arm = as.integer(table(dd$arm)[TREAT]), n_ctrl = sum(dd$arm == "Control"),
         ctrl_mean = cm, ctrl_sd = csd,
         est_sd = est / csd, lo_sd = lo / csd, hi_sd = hi / csd)
}
prep_covars_ <- function(dat) {
  for (v in COVARS) {
    if (is.factor(dat[[v]])) { if (anyNA(dat[[v]])) { dat[[v]] <- addNA(dat[[v]]); levels(dat[[v]])[is.na(levels(dat[[v]]))] <- "Missing" } }
    else if (anyNA(dat[[v]])) { dat[[paste0("miss_", v)]] <- as.integer(is.na(dat[[v]])); dat[[v]][is.na(dat[[v]])] <- mean(dat[[v]], na.rm = TRUE) }
  }
  dat
}
cov_terms_ <- function(dat) c(COVARS, grep("^miss_", names(dat), value = TRUE))

# difference between arm effects / sums, e.g. wald_contrast(dd, y, c(Strategic = 1, Suffering = 1)) tests b_S + b_Su = 0
wald_contrast <- function(dat, y, weights, adjust = FALSE) {
  dd <- dat %>% filter(!is.na(.data[[y]]))
  rhs <- "arm"; if (adjust) { dd <- prep_covars_(dd); rhs <- c("arm", cov_terms_(dd)) }
  m <- lm_robust(reformulate(rhs, y), data = dd, se_type = "HC2")
  nmz <- paste0("arm", names(weights)); b <- coef(m)[nmz]; V <- vcov(m)[nmz, nmz, drop = FALSE]
  est <- sum(weights * b); se <- sqrt(as.numeric(t(weights) %*% V %*% weights))
  csd <- sd(dd[[y]][dd$arm == "Control"]); df <- m$df.residual
  tibble(est = est, se = se, lo = est - qt(.975, df) * se, hi = est + qt(.975, df) * se,
         p = 2 * pt(-abs(est / se), df), est_sd = est / csd, lo_sd = (est - qt(.975, df) * se) / csd, hi_sd = (est + qt(.975, df) * se) / csd, n = nrow(dd))
}

# ---------------------------------------------------------------- heterogeneity
keep_levels <- function(dd, mod) {
  tb <- table(dd[[mod]], dd$arm)
  rownames(tb)[apply(tb, 1, min) >= MIN_CELL]
}
# interaction terms matching a prefix, e.g. "^arm.+:mod" for all arms or "^armStrategic:mod" for one arm
wald_inter <- function(m, pattern) {
  k <- grep(pattern, names(coef(m)), perl = TRUE); k <- k[!is.na(coef(m)[k])]
  if (length(k) == 0) return(c(stat = NA, df = 0, p = NA))
  b <- coef(m)[k]; V <- vcov(m)[k, k, drop = FALSE]
  ok <- is.finite(diag(V)) & diag(V) > 0; b <- b[ok]; V <- V[ok, ok, drop = FALSE]
  if (length(b) == 0) return(c(stat = NA, df = 0, p = NA))
  stat <- as.numeric(t(b) %*% MASS::ginv(V) %*% b); r <- qr(V)$rank
  c(stat = stat, df = r, p = pchisq(stat, r, lower.tail = FALSE))
}
# Fit outcome ~ arm * moderator on respondents with a valid outcome and a moderator level that passes the cell rule.
het_fit <- function(dat, y, mod) {
  dd <- dat %>% filter(!is.na(.data[[y]]), !is.na(.data[[mod]]))
  lv <- keep_levels(dd, mod)
  if (length(lv) < 2) return(NULL)
  dd <- dd %>% filter(.data[[mod]] %in% lv); dd$mod <- droplevels(factor(dd[[mod]], lv))
  m <- lm_robust(reformulate("arm * mod", y), data = dd, se_type = "HC2")
  list(m = m, dd = dd, levels = lv)
}
het_test <- function(dat, y, mod) {
  f <- het_fit(dat, y, mod); if (is.null(f)) return(NULL)
  w <- wald_inter(f$m, "^arm.+:mod")
  out <- tibble(mod = mod, y = y, arm = "All passages", stat = w["stat"], df = w["df"], p = w["p"], n = nrow(f$dd), levels = paste(f$levels, collapse = " | "))
  for (a in TREAT) {
    wa <- wald_inter(f$m, paste0("^arm", a, ":mod"))
    out <- bind_rows(out, tibble(mod = mod, y = y, arm = a, stat = wa["stat"], df = wa["df"], p = wa["p"], n = nrow(f$dd), levels = paste(f$levels, collapse = " | ")))
  }
  out
}
# ITT effect of each passage inside each level of a moderator (no controls, HC2); levels need >= MIN_CELL per arm
subgroup_effects <- function(dat, y, mod) {
  dd <- dat %>% filter(!is.na(.data[[y]]), !is.na(.data[[mod]])); lv <- keep_levels(dd, mod)
  bind_rows(lapply(lv, function(l) {
    s <- dd %>% filter(.data[[mod]] == l)
    r <- fit_arms(s, y)
    r$level <- l; r$n_level <- nrow(s); r
  })) %>% mutate(mod = mod, y = y)
}

# ---------------------------------------------------------------- Lee bounds
# s = 1 if the outcome is observed. Trims the arm with the higher response rate so response rates match.
lee_once <- function(y, s, z) {
  p1 <- mean(s[z == 1]); p0 <- mean(s[z == 0])
  y1 <- y[z == 1 & s == 1]; y0 <- y[z == 0 & s == 1]
  if (p1 >= p0) {
    q <- (p1 - p0) / p1; y1s <- sort(y1); k <- floor(q * length(y1s))
    lo <- mean(y1s[seq_len(length(y1s) - k)]) - mean(y0); hi <- mean(y1s[(k + 1):length(y1s)]) - mean(y0)
  } else {
    q <- (p0 - p1) / p0; y0s <- sort(y0); k <- floor(q * length(y0s))
    lo <- mean(y1) - mean(y0s[(k + 1):length(y0s)]); hi <- mean(y1) - mean(y0s[seq_len(length(y0s) - k)])
  }
  c(lo = lo, hi = hi, trim = abs(p1 - p0) / max(p1, p0))
}
lee_bounds <- function(dat, y, arm, B = 400, seed = 20261201) {
  dd <- dat %>% filter(arm %in% c("Control", !!arm)); dd$z <- as.integer(dd$arm != "Control"); dd$s <- as.integer(!is.na(dd[[y]]))
  pt <- lee_once(dd[[y]], dd$s, dd$z)
  set.seed(seed)
  bs <- replicate(B, { i <- unlist(lapply(split(seq_len(nrow(dd)), dd$z), function(ix) sample(ix, length(ix), TRUE)))
                       tryCatch(lee_once(dd[[y]][i], dd$s[i], dd$z[i])[1:2], error = function(e) c(NA, NA)) })
  tibble(arm = arm, y = y, lo = pt["lo"], hi = pt["hi"], trim = pt["trim"],
         ci_lo = quantile(bs[1, ], .025, na.rm = TRUE), ci_hi = quantile(bs[2, ], .975, na.rm = TRUE),
         resp_ctrl = mean(dd$s[dd$z == 0]), resp_arm = mean(dd$s[dd$z == 1]))
}

# BH within a family; adds q to a data frame that has a p column
add_q <- function(df, by = NULL) {
  if (is.null(by)) df %>% mutate(q = p.adjust(p, "BH")) else df %>% group_by(across(all_of(by))) %>% mutate(q = p.adjust(p, "BH")) %>% ungroup()
}
stars <- function(p) ifelse(is.na(p), "", ifelse(p < .01, "**", ifelse(p < .05, "*", ifelse(p < .10, "+", ""))))

# means with 95% CI for a plain vector
mean_ci <- function(x) { x <- x[!is.na(x)]; n <- length(x); if (n < 2) return(c(m = NA, lo = NA, hi = NA, n = n)); se <- sd(x) / sqrt(n)
  c(m = mean(x), lo = mean(x) - 1.96 * se, hi = mean(x) + 1.96 * se, n = n) }
