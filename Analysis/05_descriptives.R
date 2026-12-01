# 05_descriptives.R
# Where do Iraqi Kurds in this sample stand? Unweighted: the file has no survey weights, so these are statements about the 1,781
# respondents, not population estimates. Distributions, the five-country favorability battery, how attitudes hang together,
# drift across the fieldwork period, and who does not answer the sensitive items.
source("lib.R")
out <- list()

# ---- distributions overall and by arm -------------------------------------------------------------------------------
raw <- haven::read_dta("../Survey/KRG_survey.dta") %>% mutate(across(where(haven::is.labelled), as.numeric))
cats <- function(x, levs, labs, dkcode = -888, refcodes = c(-999, -777)) {
  lab <- ifelse(x %in% levs, labs[match(x, levs)], ifelse(x == dkcode, "Don't know", ifelse(x %in% refcodes, "No answer", NA)))
  factor(lab, c(labs, "Don't know", "No answer"))
}
dist_def <- list(
  sympathy = list(label = "Sympathize more with the Israeli or the Palestinian perspective", var = "s6_sympathy",
                  levs = 1:5, labs = c("Much more Palestinian", "Somewhat more Palestinian", "Equally both", "Somewhat more Israeli", "Much more Israeli")),
  similar  = list(label = "Kurdish and Palestinian peoples are similar", var = "s6_kurd_pal_similar", levs = 1:5,
                  labs = c("Not at all", "A little", "Somewhat", "To a large extent", "To a very large extent")),
  usa_ally = list(label = "The United States is a good ally to the Kurds", var = "s6_fav_usa_good_or_no", levs = 1:5,
                  labs = c("Strongly agree", "Somewhat agree", "Neither", "Somewhat disagree", "Strongly disagree")))
dist <- lapply(names(dist_def), function(k) {
  df <- dist_def[[k]]; x <- cats(as.numeric(raw[[df$var]]), df$levs, df$labs); ok <- !is.na(x)
  list(key = k, label = df$label, levels = levels(x),
       rows = lapply(c("All", ARM_LEVELS), function(a) { s <- if (a == "All") ok else ok & d$arm == a; tb <- table(x[s]); list(group = a, n = sum(s), pct = pct(as.numeric(tb) / sum(s), 2)) }))
})
# favorability bins for the five countries
fav_def <- c(Israel = "s6_fav_israel", Turkey = "s6_fav_turkey", Iran = "s6_fav_iran", Syria = "s6_fav_syria", `United States` = "s6_fav_usa")
bins <- function(x) { x <- as.numeric(x); factor(ifelse(x == -999, "No answer", ifelse(x == 0, "0 (very unfavorable)", ifelse(x <= 4, "1 to 4", ifelse(x == 5, "5 (midpoint)", "6 to 10")))),
                                                  c("0 (very unfavorable)", "1 to 4", "5 (midpoint)", "6 to 10", "No answer")) }
out$fav_bins <- lapply(names(fav_def), function(cn) { x <- bins(raw[[fav_def[[cn]]]]); list(country = cn, levels = levels(x),
  rows = lapply(c("All", ARM_LEVELS), function(a) { s <- if (a == "All") rep(TRUE, nrow(d)) else d$arm == a; tb <- table(x[s]); list(group = a, n = sum(s), pct = pct(as.numeric(tb) / sum(s), 2)) })) })
fv <- d %>% select(Israel = fav_isr, Turkey = fav_turkey, Iran = fav_iran, Syria = fav_syria, `United States` = fav_usa)
out$fav_summary <- bind_rows(lapply(names(fv), function(cn) { x <- fv[[cn]]; x <- x[!is.na(x)]; se <- sd(x) / sqrt(length(x))
  tibble(country = cn, mean = mean(x), lo = mean(x) - 1.96 * se, hi = mean(x) + 1.96 * se, median = median(x), share0 = mean(x == 0), share_ge5 = mean(x >= 5), n = length(x)) }))
# paired comparisons with Israel (same respondent)
pair <- bind_rows(lapply(setdiff(names(fv), "Israel"), function(cn) { ok <- !is.na(fv$Israel) & !is.na(fv[[cn]]); df <- fv$Israel[ok] - fv[[cn]][ok]; se <- sd(df) / sqrt(length(df))
  tibble(country = cn, mean_diff = mean(df), lo = mean(df) - 1.96 * se, hi = mean(df) + 1.96 * se, israel_lower = mean(df < 0), israel_equal = mean(df == 0), israel_higher = mean(df > 0), n = length(df)) }))
out$fav_pairs <- pair

# ---- outcomes by arm: means and shares (descriptive companion to 02) -------------------------------------------------------
out$means_by_arm <- bind_rows(lapply(OUTCOMES$key, function(y) d %>% filter(!is.na(.data[[y]])) %>% group_by(arm) %>%
  summarise(m = mean(.data[[y]]), sd = sd(.data[[y]]), n = n(), .groups = "drop") %>% mutate(se = sd / sqrt(n), lo = m - 1.96 * se, hi = m + 1.96 * se, y = y)))

# ---- how attitudes hang together --------------------------------------------------------------------------------------------------
cm <- d %>% transmute(`Sympathy toward Israelis` = sym_isr, `Israel favorability` = fav_isr, `Israel vs other countries` = fav_isr_rel, `US favorability` = fav_usa,
                      `Turkey favorability` = fav_turkey, `Iran favorability` = fav_iran, `Syria favorability` = fav_syria, `US a good ally` = usa_ally, `Kurd-Palestinian similarity` = similar,
                      `Trust in Arabs` = x_trust, `Kurdish identity` = x_kurdid, `Prayer frequency` = x_prayer)
cc <- cor(cm, use = "pairwise.complete.obs", method = "spearman")
out$corr <- list(labels = colnames(cc), matrix = round(cc, 3))
# general favorability style: mean of the four other countries
out$style <- tibble(r_isr_with_others = cor(d$fav_isr, d$fav_others, use = "complete.obs"), r_sym_with_style = cor(d$sym_isr, d$fav_others, use = "complete.obs"))

# ---- drift over fieldwork ---------------------------------------------------------------------------------------------------------------
out$by_week <- bind_rows(lapply(c("fav_isr", "sym_isr", "sh_pal_strong", "similar", "fav_isr_any"), function(y) d %>% filter(!is.na(.data[[y]])) %>% group_by(week, gov) %>%
  summarise(m = mean(.data[[y]]), n = n(), .groups = "drop") %>% mutate(y = y)))
out$by_day <- bind_rows(lapply(c("fav_isr", "sh_pal_strong"), function(y) d %>% filter(!is.na(.data[[y]])) %>% group_by(date) %>% summarise(m = mean(.data[[y]]), n = n(), .groups = "drop") %>% mutate(y = y, date = as.character(date))))
out$treated_share_by_day <- d %>% group_by(date = as.character(date)) %>% summarise(n = n(), treated = mean(treated), .groups = "drop")

# ---- sample composition and non-response --------------------------------------------------------------------------------------------------
samp <- bind_rows(lapply(MODS$key, function(k) { x <- d[[k]]; tb <- table(x, useNA = "no"); tibble(mod = k, label = MODS$label[MODS$key == k], timing = MODS$timing[MODS$key == k], level = names(tb), n = as.integer(tb), pct = pct(as.numeric(tb) / sum(tb)), missing = sum(is.na(x))) }))
out$sample <- samp
miss_rate <- function(y) { z <- as.integer(is.na(d[[y]])); tibble(item = y, rate = pct(mean(z))) }
out$nonresp_overall <- bind_rows(lapply(c("sym_isr", "fav_isr", "fav_usa", "fav_turkey", "fav_iran", "fav_syria", "similar", "usa_ally"), miss_rate))
nr_by <- bind_rows(lapply(c("m_gov", "m_educ", "m_age", "m_prayer", "m_party", "m_kurdid", "m_trust"), function(k) d %>% filter(!is.na(.data[[k]])) %>% group_by(level = as.character(.data[[k]])) %>%
  summarise(sym_missing = pct(mean(is.na(sym_isr))), fav_isr_missing = pct(mean(is.na(fav_isr))), n = n(), .groups = "drop") %>% mutate(mod = k, label = MODS$label[MODS$key == k])))
out$nonresp_by <- nr_by
# do the people who skip the sympathy item look different on the Israel rating? (those who rated Israel)
out$skip_sym_fav <- d %>% filter(!is.na(fav_isr)) %>% group_by(skipped_sympathy = is.na(sym_isr)) %>% summarise(n = n(), mean_fav_isr = mean(fav_isr), share_any_warmth = mean(fav_isr > 0), .groups = "drop")

# ---- typology by place --------------------------------------------------------------------------------------------------------------------
tp <- readRDS("typology.rds"); dd <- d %>% left_join(tp, by = "id")
out$typology_by_gov <- dd %>% count(gov, type) %>% group_by(gov) %>% mutate(share = pct(n / sum(n))) %>% ungroup()

saveRDS(out, "out05_descriptives.rds")
cat("== favorability summary\n"); print(as.data.frame(out$fav_summary %>% mutate(across(where(is.numeric), ~ round(.x, 3)))), row.names = FALSE)
cat("\n== Israel vs others (paired)\n"); print(as.data.frame(pair %>% mutate(across(where(is.numeric), ~ round(.x, 3)))), row.names = FALSE)
cat("\n== style\n"); print(out$style)
cat("\n== correlations (rows: Israel items)\n"); print(round(cc[c("Sympathy toward Israelis", "Israel favorability", "Israel vs other countries"), ], 2))
cat("\n== sympathy / similarity distribution (all)\n"); for (dd_ in dist) { cat(dd_$label, "\n"); print(setNames(dd_$rows[[1]]$pct, dd_$levels)) }
cat("\n== skip sympathy vs Israel rating\n"); print(out$skip_sym_fav)
cat("\n== nonresp by gov/educ\n"); print(as.data.frame(nr_by %>% filter(mod %in% c("m_gov", "m_educ", "m_age")) %>% select(label, level, sym_missing, fav_isr_missing, n)), row.names = FALSE)
cat("\n== by week (fav_isr)\n"); print(as.data.frame(out$by_week %>% filter(y == "fav_isr") %>% mutate(m = round(m, 2))), row.names = FALSE)
saveRDS(dist, "dist_list.rds")
out$dist <- dist
saveRDS(out, "out05_descriptives.rds")
