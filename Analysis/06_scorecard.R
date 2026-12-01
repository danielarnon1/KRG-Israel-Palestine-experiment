# 06_scorecard.R
# Turns each expectation in 00_expectations.md into a verdict, using the estimates from 02-04.
# Verdict rule (fixed in advance, same threshold as the heterogeneity analyses):
#   Supported       predicted sign and BH q < .10 inside the hypothesis family
#   Opposite        reverse sign and BH q < .10
#   Suggestive      predicted sign, uncorrected p < .05 but q >= .10
#   Not detected    anything else; the 95% CI says which effect sizes are ruled out
source("lib.R")
e2 <- readRDS("out02_effects.rds"); e3 <- readRDS("out03_heterogeneity.rds"); e4 <- readRDS("out04_correlates.rds")

verdict <- function(sign_ok, p, q) ifelse(!is.na(q) & q < .10 & sign_ok, "Supported", ifelse(!is.na(q) & q < .10 & !sign_ok, "Opposite",
                    ifelse(!is.na(p) & p < .05 & sign_ok, "Suggestive", "Not detected")))
fmt <- function(x, k = 2) formatC(x, digits = k, format = "f")
ci_txt <- function(est, lo, hi, unit = " SD") paste0(ifelse(est >= 0, "+", ""), fmt(est), unit, " (95% CI ", fmt(lo), " to ", fmt(hi), ")")

rows <- list()
add <- function(id, account, claim, prediction, test, estimate, p, q, verdict, note = "", ys = NA, arm = NA) {
  rows[[length(rows) + 1]] <<- tibble(id = id, account = account, claim = claim, prediction = prediction, test = test, estimate = estimate, p = p, q = q, verdict = verdict, note = note)
}
ef <- e2$effects %>% filter(model == "no")

# E1-E3: orientation index
g <- function(y, a) ef %>% filter(y == !!y, arm == a)
r <- g("orient", "Strategic")
add("E1", "Strategic alliance", "The strategic passage moves respondents toward Israel", "positive", "Strategic vs control, orientation index", ci_txt(r$est_sd, r$lo_sd, r$hi_sd), r$p, r$q, verdict(r$est > 0, r$p, r$q),
    "Israel favorability and sympathy are floor-bound, so there is little room to move toward Israel.")
r <- g("orient", "Suffering")
add("E2", "Shared suffering", "The shared-persecution passage moves respondents toward Palestinians", "negative", "Suffering vs control, orientation index", ci_txt(r$est_sd, r$lo_sd, r$hi_sd), r$p, r$q, verdict(r$est < 0, r$p, r$q), "")
r <- g("orient", "Religious")
add("E3", "Religious solidarity", "The shared-Muslim-identity passage moves respondents toward Palestinians", "negative", "Religious vs control, orientation index", ci_txt(r$est_sd, r$lo_sd, r$hi_sd), r$p, r$q, verdict(r$est < 0, r$p, r$q),
    "The same passage also lowers ratings of the US, Turkey and Iran, so this is not specific to Israel (see the Israel-relative outcome).")
# E4: mechanism, similarity
for (a in c("Suffering", "Religious")) { r <- g("similar", a)
  add(paste0("E4", ifelse(a == "Suffering", "a", "b")), ifelse(a == "Suffering", "Shared suffering", "Religious solidarity"), paste0("The ", tolower(a), " passage raises perceived Kurd-Palestinian similarity"), "positive",
      paste0(a, " vs control, similarity (1-5)"), ci_txt(r$est_sd, r$lo_sd, r$hi_sd), r$p, r$q, verdict(r$est > 0, r$p, r$q),
      "Manipulation check. Time on the passage screen was short (22% under 3 seconds); among longer readers the similarity effect turns positive (see dose check).") }
# E5: strategy vs solidarity
st <- e2$strategy_vs_solidarity %>% filter(model == "no", y == "orient")
for (cn in c("Strategic vs Suffering (b_S + b_Su)", "Strategic vs Religious (b_S + b_R)")) { r <- st %>% filter(contrast == cn)
  who <- ifelse(grepl("Suffering", cn), "Suffering", "Religious")
  add(ifelse(who == "Suffering", "E5a", "E5b"), "Strategy vs solidarity", paste0("The ", tolower(who), " passage moves attitudes more than the strategic passage"), "negative sum (solidarity stronger)",
      paste0("b_strategic + b_", tolower(who), ", orientation index"), ci_txt(r$est_sd, r$lo_sd, r$hi_sd), r$p, r$q, verdict(r$est < 0, r$p, r$q),
      "A negative sum means solidarity moves attitudes more than strategy; a positive sum means the reverse. Neither passage moves attitudes reliably, so the contrast is uninformative about which frame is stronger.") }
# E6-E8 targeted heterogeneity
tg <- e3$targeted
pick <- function(id, y, mod) tg %>% filter(id == !!id, y == !!y, mod == !!mod)
r <- pick("E6", "orient", "m_anfal"); d6 <- as.numeric(r$diff)
add("E6", "Shared suffering", "The shared-persecution effect is larger among respondents whose family was harmed in Anfal", "negative interaction", "Suffering x family harmed in Anfal, orientation index", paste0("Interaction ", ifelse(d6 >= 0, "+", ""), fmt(d6), " scale points"), r$joint_p, r$q, ifelse(r$joint_p < .05 & d6 < 0, "Suggestive", "Not detected"), "Moderator asked after the passage; the passages do not move it (p = .84).")
r <- pick("E7", "orient", "m_prayer"); d7 <- as.numeric(r$diff)
add("E7", "Religious solidarity", "The religious effect is larger among respondents who pray several times a day", "negative interaction", "Religious x prays several times a day, orientation index", paste0("Interaction ", ifelse(d7 >= 0, "+", ""), fmt(d7), " scale points"), r$joint_p, r$q, ifelse(r$joint_p < .05 & d7 < 0, "Suggestive", "Not detected"), "")
r <- pick("E8", "orient", "m_threat")
add("E8a", "Strategic calculation", "The strategic effect is larger when the main threat is Iran or an Arab-dominated actor", "positive interaction", "Strategic x biggest threat, orientation index", paste0("Joint test p = ", fmt(r$joint_p, 3)), r$joint_p, r$q, "Not detected", "")
r <- pick("E8", "orient", "m_trust")
add("E8b", "Strategic calculation", "The strategic effect is larger among those who distrust Arabs", "positive interaction", "Strategic x trust in Arabs, orientation index", paste0("Joint test p = ", fmt(r$joint_p, 3)), r$joint_p, r$q, "Not detected", "")
r <- pick("E8", "orient", "m_usaally")
add("E8c", "Strategic calculation", "The strategic effect is larger among those who do not see the US as a good ally", "positive interaction", "Strategic x US as an ally, orientation index", paste0("Joint test p = ", fmt(r$joint_p, 3)), r$joint_p, r$q, "Not detected", "The US-ally item was asked after the passage; the passages do not move it (p = .69).")
# E9-E11 correlates (all-respondent model, orientation index, SD units)
cf <- e4$coefs %>% filter(sample == "all"); jt <- e4$joint
c1 <- function(y, var, lvl) cf %>% filter(y == !!y, var == !!var, level == lvl)
r <- c1("orient", "m_prayer", "Prays several times a day"); rj <- jt %>% filter(y == "orient", var == "m_prayer")
add("E9a", "Religious solidarity", "Frequent prayer goes with more pro-Palestinian attitudes (orientation index)", "negative", "Prays several times a day vs less often, adjusted", ci_txt(r$est, r$lo, r$hi), r$p, rj$q, verdict(r$est < 0, r$p, rj$q), "")
r <- c1("similar", "m_prayer", "Prays several times a day"); rj <- jt %>% filter(y == "similar", var == "m_prayer")
add("E9b", "Religious solidarity", "Frequent prayer goes with seeing Palestinians as similar to Kurds", "positive", "Prays several times a day vs less often, adjusted, similarity", ci_txt(r$est, r$lo, r$hi), r$p, rj$q, verdict(r$est > 0, r$p, rj$q),
    "Religiosity goes with identification with Palestinians, not with the sympathy or favorability outcomes.")
r <- c1("orient", "m_anfal", "Family harmed in Anfal"); rj <- jt %>% filter(y == "orient", var == "m_anfal")
add("E10a", "Shared suffering", "Family Anfal harm (no direction pre-registered)", "either", "Family harmed in Anfal vs not, adjusted, orientation index", ci_txt(r$est, r$lo, r$hi), r$p, rj$q, ifelse(rj$q < .10, "Association found", "Not detected"), "Positive means toward Israel (enemy-of-enemy), negative toward Palestinians (solidarity).")
r <- c1("orient", "m_arab", "Family harmed by Arabization"); rj <- jt %>% filter(y == "orient", var == "m_arab")
add("E10b", "Shared suffering", "Family harm from Arabization (same logic, exploratory)", "either", "Family harmed by Arabization vs not, adjusted, orientation index", ci_txt(r$est, r$lo, r$hi), r$p, rj$q, ifelse(rj$q < .10, "Association found", "Not detected"), "Positive means toward Israel. Harm also goes with seeing Palestinians as similar (see similarity model).")
r <- c1("orient", "m_kurdid", "Being Kurdish is very important"); rj <- jt %>% filter(y == "orient", var == "m_kurdid")
add("E11a", "Strategic calculation", "Stronger Kurdish identity goes with more pro-Israel attitudes", "positive", "Being Kurdish very important vs less, adjusted, orientation index", ci_txt(r$est, r$lo, r$hi), r$p, rj$q, verdict(r$est > 0, r$p, rj$q), "")
r <- c1("orient", "m_trust", "Trusts Arabs"); rj <- jt %>% filter(y == "orient", var == "m_trust")
add("E11b", "Strategic calculation", "Distrust of Arabs goes with more pro-Israel attitudes (so trust goes with less)", "negative for trust", "Trusts Arabs vs distrusts, adjusted, orientation index", ci_txt(r$est, r$lo, r$hi), r$p, rj$q, verdict(r$est < 0, r$p, rj$q), "71% of respondents distrust Arabs, but trust is unrelated to Israel and Palestine attitudes.")
r <- c1("fav_isr", "m_threat", "Iran"); rj <- jt %>% filter(y == "fav_isr", var == "m_threat")
add("E11c", "Strategic calculation", "Naming Iran (rather than an Arab-dominated actor) as the main threat goes with warmer views of Israel", "positive", "Iran vs Iraqi government/militias/extremists as the main threat, adjusted, Israel favorability", ci_txt(r$est, r$lo, r$hi), r$p, rj$q, verdict(r$est > 0, r$p, rj$q), "")
sc <- bind_rows(rows)

saveRDS(sc, "out06_scorecard.rds")
print(as.data.frame(sc %>% transmute(id, verdict, estimate, p = round(p, 4), q = round(q, 3))), row.names = FALSE)
