# 03_heterogeneity.R
# Who responds to which passage? Same method as the Genocide Perceptions and Civilian Witnessing analyses:
#   outcome ~ arm * moderator (OLS, HC2), joint robust Wald test that every arm x moderator term is zero, Benjamini-Hochberg q-values
#   across moderators within an outcome, flagged at q < .10; a moderator level enters only if every arm has >= 20 respondents in it.
# Moderators measured after the passage ("post" in MODS) are tested separately in 01_randomization_and_quality.R (no arm moves them).
# Targeted tests E6-E8 are the pre-specified ones in 00_expectations.md; everything else is exploratory.
source("lib.R")
out <- list()

HET_Y <- c("orient", "sym_isr", "fav_isr", "similar", "sh_pal_strong", "fav_isr_any")
ALL_MODS <- c(MODS$key, "m_order", "m_week")
mod_label <- function(k) ifelse(k %in% MODS$key, MODS$label[match(k, MODS$key)], ifelse(k == "m_order", "Question order (similarity vs sympathy first)", "Interview week"))
mod_acct  <- function(k) ifelse(k %in% MODS$key, MODS$account[match(k, MODS$key)], "Design check")
mod_time  <- function(k) ifelse(k %in% MODS$key, MODS$timing[match(k, MODS$key)], "pre")

# ---- joint and arm-specific tests -----------------------------------------------------------
het <- bind_rows(lapply(HET_Y, function(y) bind_rows(lapply(ALL_MODS, function(k) het_test(d, y, k)))))
het <- het %>% mutate(label = mod_label(mod), account = mod_acct(mod), timing = mod_time(mod))
# BH across moderators within outcome for the joint test; BH across moderators within outcome x arm for arm-specific tests
het <- het %>% group_by(y, arm) %>% mutate(q = p.adjust(p, "BH")) %>% ungroup()
out$het <- het

# ---- subgroup effects and group means for every moderator level ---------------------------------
sub <- bind_rows(lapply(HET_Y, function(y) bind_rows(lapply(ALL_MODS, function(k) subgroup_effects(d, y, k)))))
out$subgroup_effects <- sub %>% mutate(label = mod_label(mod))
gm <- bind_rows(lapply(HET_Y, function(y) bind_rows(lapply(ALL_MODS, function(k) {
  dd <- d %>% filter(!is.na(.data[[y]]), !is.na(.data[[k]]))
  dd %>% group_by(level = as.character(.data[[k]]), arm) %>% summarise(m = mean(.data[[y]]), sd = sd(.data[[y]]), n = n(), .groups = "drop") %>% mutate(y = y, mod = k)
}))))
out$group_means <- gm

# ---- targeted pre-specified tests (E6-E8) ------------------------------------------------------------
targeted_one <- function(id, y, arm, mod, label, expect) {
  f <- het_fit(d, y, mod); if (is.null(f)) return(NULL)
  w <- wald_inter(f$m, paste0("^arm", arm, ":mod"))
  # difference in the arm effect between the focal level and the reference level
  nm_ <- grep(paste0("^arm", arm, ":mod"), names(coef(f$m)), value = TRUE)
  b <- coef(f$m)[nm_]; se <- f$m$std.error[nm_]
  tibble(id = id, y = y, arm = arm, mod = mod, label = label, expected = expect, terms = paste(sub(paste0("^arm", arm, ":mod"), "", nm_), collapse = " ; "),
         diff = paste(round(b, 3), collapse = " ; "), joint_p = w["p"], n = nrow(f$dd))
}
tg <- bind_rows(
  targeted_one("E6", "orient",  "Suffering", "m_anfal",  "Suffering passage x family harmed in Anfal", "Suffering effect more toward Palestinians (negative) among the harmed"),
  targeted_one("E6", "similar", "Suffering", "m_anfal",  "Suffering passage x family harmed in Anfal", "Suffering passage raises similarity more among the harmed (positive)"),
  targeted_one("E6", "sym_isr", "Suffering", "m_anfal",  "Suffering passage x family harmed in Anfal", "Negative"),
  targeted_one("E7", "orient",  "Religious", "m_prayer", "Religious passage x prays several times a day", "Religious effect more toward Palestinians (negative) among the very religious"),
  targeted_one("E7", "similar", "Religious", "m_prayer", "Religious passage x prays several times a day", "Positive"),
  targeted_one("E7", "sym_isr", "Religious", "m_prayer", "Religious passage x prays several times a day", "Negative"),
  targeted_one("E8", "orient",  "Strategic", "m_threat", "Strategic passage x biggest threat", "Strategic effect (toward Israel) larger when the main threat is Iran or an Arab-dominated actor"),
  targeted_one("E8", "orient",  "Strategic", "m_trust",  "Strategic passage x trust in Arabs", "Strategic effect larger among those who distrust Arabs"),
  targeted_one("E8", "orient",  "Strategic", "m_usaally","Strategic passage x US as an ally", "Strategic effect larger among those who do not see the US as a good ally"),
  targeted_one("E8", "fav_isr", "Strategic", "m_threat", "Strategic passage x biggest threat", "As above"),
  targeted_one("E8", "fav_isr", "Strategic", "m_trust",  "Strategic passage x trust in Arabs", "As above"),
  targeted_one("E8", "fav_isr", "Strategic", "m_usaally","Strategic passage x US as an ally", "As above")) %>%
  group_by(id) %>% mutate(q = p.adjust(joint_p, "BH")) %>% ungroup()
out$targeted <- tg

# ---- does the effect depend on where the passage was heard? (exposure differs a lot by place) -----------
loc <- bind_rows(lapply(c("orient", "fav_isr", "similar", "sh_pal_strong"), function(y) bind_rows(lapply(c("m_gov", "m_center", "m_week"), function(k) subgroup_effects(d, y, k)))))
out$by_place <- loc

saveRDS(out, "out03_heterogeneity.rds")
cat("== joint tests, q < .20 or p < .05\n")
print(as.data.frame(het %>% filter(arm == "All passages", (q < .2 | p < .05)) %>% transmute(y, label, timing, p = round(p, 4), q = round(q, 3), n)), row.names = FALSE)
cat("\n== arm-specific tests, q < .20\n")
print(as.data.frame(het %>% filter(arm != "All passages", q < .2) %>% transmute(y, arm, label, p = round(p, 4), q = round(q, 3), n)), row.names = FALSE)
cat("\n== targeted\n"); print(as.data.frame(tg %>% transmute(id, y, label, terms, diff, p = round(joint_p, 4), q = round(q, 3), n)), row.names = FALSE)
cat("\n== number of tests:", nrow(het %>% filter(arm == "All passages")), "; flagged joint q<.10:", sum(het$q < .10 & het$arm == "All passages", na.rm = TRUE), "; expected by chance at p<.05:", round(.05 * nrow(het %>% filter(arm == "All passages")), 1), "\n")
cat("\n== by place (orient)\n"); print(as.data.frame(loc %>% filter(y == "orient") %>% transmute(mod, level, arm, n_level, est = round(est, 3), est_sd = round(est_sd, 3), p = round(p, 3))), row.names = FALSE)
cat("\n== similarity by order x arm\n"); print(as.data.frame(out$subgroup_effects %>% filter(y == "similar", mod == "m_order") %>% transmute(level, arm, n_level, est = round(est, 3), p = round(p, 3))), row.names = FALSE)

# ---- calibration of the joint test (permute arm labels = sharp null of no effect for anyone) ---------------------------------
# Shows whether the joint Wald test over- or under-rejects in this sample. 60 permutations x 10 moderators x 3 outcomes.
set.seed(7); cal_mods <- c("m_anfal", "m_prayer", "m_trust", "m_threat", "m_kurdid", "m_gov", "m_educ", "m_party", "m_age", "m_discrim"); cal_y <- c("orient", "fav_isr", "similar")
cal <- bind_rows(lapply(1:60, function(b) { dd <- d; dd$arm <- sample(dd$arm); bind_rows(lapply(cal_y, function(y) bind_rows(lapply(cal_mods, function(k) { r <- het_test(dd, y, k); if (is.null(r)) NULL else r[r$arm == "All passages", c("y", "mod", "p")] })))) }))
out$calib <- tibble(n_tests = nrow(cal), share_p05 = mean(cal$p < .05), share_p10 = mean(cal$p < .10), median_p = median(cal$p))
saveRDS(out, "out03_heterogeneity.rds")
cat("\n== calibration under permuted arm labels: share p<.05 =", round(out$calib$share_p05, 3), ", p<.10 =", round(out$calib$share_p10, 3), "\n")
