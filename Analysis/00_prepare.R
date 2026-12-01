# 00_prepare.R — shared recoding for every script in this folder.
# Run from this folder (Rscript 00_prepare.R) or source() it. Reads ../Survey/KRG_survey.dta and writes krg_analysis.rds.
#
# Conventions (same as the other survey projects):
#   * Negative codes are missing-data codes: -777 prefer not to say, -888 don't know, -999 no answer / refused.
#     They become NA, but each outcome keeps explicit dk_/ref_ flags so non-response can be analysed as an outcome.
#   * Outcomes with a floor (Israel favorability) also get 0/1 share versions on the full sample.
#   * Moderator labels contain no ":" (it breaks interaction-term grep in 04_heterogeneity.R).
#   * Module order in the questionnaire: 1 ids, 2 background, 3 identity, 5 threat, 6 passage + outcomes, 7 harm.
#     Module 7 (Anfal / Arabization harm) and the Iran-war items inside module 6 come AFTER the passage; they are tagged
#     timing = "post" and are only used as moderators after testing that the arms do not move them (see 02_randomization.R).

suppressMessages({ library(haven); library(dplyr); library(tidyr); library(stringr) })

DATA <- "../Survey/KRG_survey.dta"
raw  <- read_dta(DATA)
nm   <- function(x) { x <- as.numeric(x); ifelse(x < 0, NA, x) }          # missing codes -> NA
is_dk  <- function(x) as.numeric(x) %in% -888
is_ref <- function(x) as.numeric(x) %in% c(-999, -777)

# ---------------------------------------------------------------- design variables
ARM_LEVELS <- c("Control", "Strategic", "Religious", "Suffering")
ARM_LABELS <- c(Control   = "Control (no passage)",
                Strategic = "Strategic: Israel backed 2017 independence",
                Religious = "Religious: shared Muslim identity",
                Suffering = "Suffering: shared state persecution")
ARM_TEXT <- c(Control   = "No passage was read.",
              Strategic = "In 2017 Israel was one of the few countries that openly supported Kurdish independence; the Israeli PM said Israel supports the legitimate efforts of the Kurdish people to achieve their own state.",
              Religious = "Kurds in Iraq and Palestinians share a religious identity, since most people on both sides are Muslim.",
              Suffering = "Kurds in Iraq and Palestinians share a historical experience: both peoples faced state persecution while seeking self-determination.")

sd_lab <- function(v) as.character(as_factor(raw[[v]]))
gov    <- as.character(as_factor(raw$s1_gov))
subd   <- coalesce(sd_lab("s1_subdist_erbil"), sd_lab("s1_subdist_duhok"), sd_lab("s1_subdist_sul"))

d <- tibble(
  id    = seq_len(nrow(raw)),
  date  = as.Date(raw$s1_date),
  week  = cut(as.Date(raw$s1_date), as.Date(c("2026-10-25", "2026-11-01", "2026-11-08", "2026-11-17")),
              labels = c("26 Oct to 1 Nov", "2 to 8 Nov", "9 to 16 Nov")),
  gov   = factor(gov, c("Erbil", "Duhok", "Sulaymaniyah")),
  subdist = paste(gov, subd),                                             # PSU used for clustering
  arm   = factor(ARM_LEVELS[as.numeric(raw$s6_cond)], ARM_LEVELS),
  treated = as.integer(as.numeric(raw$s6_cond) > 1),
  q_order = ifelse(as.numeric(raw$s6_q12_order) == 1, "Similarity first", ifelse(as.numeric(raw$s6_q12_order) == 2, "Sympathy first", NA)),
  treat_sec = as.numeric(raw$s6_treat_seconds),
  m6_sec  = as.numeric(difftime(raw$ts_6_end, raw$ts_6_start, units = "secs")),
  m6_start_hour = as.integer(format(raw$ts_6_start, "%H"))
)
stopifnot(!anyNA(d$arm), !anyNA(d$gov), nrow(d) == 1781)
d$urban_center <- ifelse(grepl("Center$", subd), "Sub-district center", "Outlying area")

# ---------------------------------------------------------------- outcomes
sym   <- nm(raw$s6_sympathy)                                                # 1 much more Palestinian ... 5 much more Israeli
d$sym_isr      <- sym - 3                                                   # -2 ... +2, higher = more toward Israelis
d$sh_pal       <- as.integer(ifelse(is.na(sym), 0, sym <= 2))
d$sh_pal_strong<- as.integer(ifelse(is.na(sym), 0, sym == 1))
d$sh_equal     <- as.integer(ifelse(is.na(sym), 0, sym == 3))
d$sh_isr       <- as.integer(ifelse(is.na(sym), 0, sym >= 4))
d$sh_dk        <- as.integer(is.na(sym))                                    # don't know or no answer
stopifnot(all(d$sh_pal + d$sh_equal + d$sh_isr + d$sh_dk == 1))
d$dk_sym  <- as.integer(is_dk(raw$s6_sympathy));  d$ref_sym <- as.integer(is_ref(raw$s6_sympathy))

d$fav_isr    <- nm(raw$s6_fav_israel)
d$fav_turkey <- nm(raw$s6_fav_turkey); d$fav_iran <- nm(raw$s6_fav_iran)
d$fav_syria  <- nm(raw$s6_fav_syria);  d$fav_usa  <- nm(raw$s6_fav_usa)
d$fav_isr_any <- as.integer(d$fav_isr > 0)                                  # any warmth at all
d$fav_isr_ge5 <- as.integer(d$fav_isr >= 5)                                 # neutral or favorable
d$fav_isr_gt5 <- as.integer(d$fav_isr > 5)                                  # clearly favorable
others <- cbind(d$fav_turkey, d$fav_iran, d$fav_syria, d$fav_usa)
d$fav_others  <- ifelse(rowSums(!is.na(others)) >= 3, rowMeans(others, na.rm = TRUE), NA)
d$fav_isr_rel <- d$fav_isr - d$fav_others                                   # Israel relative to the other four countries
d$ref_fav_isr <- as.integer(is_ref(raw$s6_fav_israel))

d$similar     <- nm(raw$s6_kurd_pal_similar)                               # 1 not at all ... 5 very large extent
d$sim_hi      <- as.integer(d$similar >= 4)
d$dk_sim      <- as.integer(is_dk(raw$s6_kurd_pal_similar)); d$ref_sim <- as.integer(is_ref(raw$s6_kurd_pal_similar))
d$usa_ally    <- 6 - nm(raw$s6_fav_usa_good_or_no)                         # 1 strongly disagree ... 5 strongly agree
d$dk_usa      <- as.integer(is_dk(raw$s6_fav_usa_good_or_no))

# primary index: mean of control-standardized sympathy balance and Israel favorability, re-standardized in control
ctl <- d$arm == "Control"
z <- function(x) (x - mean(x[ctl], na.rm = TRUE)) / sd(x[ctl], na.rm = TRUE)
zs <- cbind(z(d$sym_isr), z(d$fav_isr))
d$orient_raw <- ifelse(rowSums(!is.na(zs)) >= 1, rowMeans(zs, na.rm = TRUE), NA)
d$orient     <- z(d$orient_raw)
d$orient_both <- ifelse(rowSums(!is.na(zs)) == 2, d$orient, NA)             # robustness: only respondents with both items

# ---------------------------------------------------------------- background and moderators
cut_or <- function(x, br, lab) cut(x, br, lab, right = TRUE)
age <- as.numeric(raw$s2_age)
educ <- nm(raw$s2_educ); inc <- nm(raw$s2_income); pray <- nm(raw$s2_prayer)
party_attach <- nm(raw$s2_party_attach); party <- as.numeric(raw$s2_party)
thr <- as.numeric(raw$s5_main_threat)

d <- d %>% mutate(
  age = age,
  educ_n = educ, income_strain = inc, prayer = pray,
  m_gov = gov,
  m_age = cut_or(age, c(17, 29, 44, 120), c("18 to 29", "30 to 44", "45 and older")),
  m_educ = factor(case_when(educ <= 2 ~ "Basic or less", educ %in% 3:4 ~ "Secondary or vocational", educ >= 5 ~ "Institute or university"),
                  c("Basic or less", "Secondary or vocational", "Institute or university")),
  m_income = factor(case_when(inc <= 2 ~ "Income covers expenses", inc >= 3 ~ "Income does not cover expenses"),
                    c("Income covers expenses", "Income does not cover expenses")),
  m_prayer = factor(case_when(pray == 5 ~ "Prays several times a day", pray <= 4 ~ "Prays less often"),
                    c("Prays less often", "Prays several times a day")),
  m_polint = factor(case_when(nm(raw$s2_pol_interest) >= 3 ~ "Interested in politics", nm(raw$s2_pol_interest) <= 2 ~ "Not interested in politics"),
                    c("Not interested in politics", "Interested in politics")),
  m_socmed = factor(case_when(nm(raw$s2_social_media) >= 3 ~ "Uses social media often", nm(raw$s2_social_media) <= 2 ~ "Rarely or never"),
                    c("Rarely or never", "Uses social media often")),
  m_intlnews = factor(case_when(nm(raw$s2_follow_intl_news) >= 4 ~ "Follows international news weekly", nm(raw$s2_follow_intl_news) <= 3 ~ "Follows it less often"),
                      c("Follows it less often", "Follows international news weekly")),
  m_party = factor(case_when(party_attach == 1 ~ "No party attachment",
                             party_attach == 2 & party == 1 ~ "KDP",
                             party_attach == 2 & party == 2 ~ "PUK",
                             party_attach == 2 & party %in% c(3, 4, 5, 6, -97) ~ "Other party"),
                   c("No party attachment", "KDP", "PUK", "Other party")),
  m_voted = factor(case_when(nm(raw$s2_voted_2025) == 2 ~ "Voted in 2025", nm(raw$s2_voted_2025) == 1 ~ "Did not vote"),
                   c("Did not vote", "Voted in 2025")),
  m_kurdid = factor(case_when(nm(raw$s3_id_kurd) == 4 ~ "Being Kurdish is very important", nm(raw$s3_id_kurd) <= 3 ~ "Being Kurdish is less important"),
                    c("Being Kurdish is less important", "Being Kurdish is very important")),
  m_iraqid = factor(case_when(nm(raw$s3_id_iraqi) >= 3 ~ "Being Iraqi is important", nm(raw$s3_id_iraqi) <= 2 ~ "Being Iraqi is not important"),
                    c("Being Iraqi is not important", "Being Iraqi is important")),
  m_discrim = factor(case_when(nm(raw$s3_discrim_kurd) >= 4 ~ "Treated differently as a Kurd, large extent", nm(raw$s3_discrim_kurd) <= 3 ~ "Treated differently as a Kurd, little or somewhat"),
                     c("Treated differently as a Kurd, little or somewhat", "Treated differently as a Kurd, large extent")),
  m_fair = factor(case_when(nm(raw$s3_fair_krg) <= 2 ~ "Treated unfairly in the KRG", nm(raw$s3_fair_krg) == 3 ~ "Neither fairly nor unfairly", nm(raw$s3_fair_krg) >= 4 ~ "Treated fairly in the KRG"),
                  c("Treated unfairly in the KRG", "Neither fairly nor unfairly", "Treated fairly in the KRG")),
  m_belong = factor(case_when(nm(raw$s3_belong_krg) >= 9 ~ "Strong belonging to the KRG", nm(raw$s3_belong_krg) <= 8 ~ "Weaker belonging to the KRG"),
                    c("Weaker belonging to the KRG", "Strong belonging to the KRG")),
  m_contact = factor(case_when(nm(raw$s3_contact_arabs) >= 2 ~ "Mixes with Arabs", nm(raw$s3_contact_arabs) == 1 ~ "Never mixes with Arabs"),
                     c("Never mixes with Arabs", "Mixes with Arabs")),
  m_trust = factor(case_when(nm(raw$s3_trust_arabs) <= 2 ~ "Distrusts Arabs", nm(raw$s3_trust_arabs) == 3 ~ "Neither trusts nor distrusts Arabs", nm(raw$s3_trust_arabs) >= 4 ~ "Trusts Arabs"),
                   c("Distrusts Arabs", "Neither trusts nor distrusts Arabs", "Trusts Arabs")),
  m_threat = factor(case_when(thr == 3 ~ "Iran", thr == 4 ~ "Turkey", thr %in% c(1, 5, 6) ~ "Iraqi government, militias or extremists",
                              thr %in% c(2, 97, -999) ~ "KRG, other or refused"),
                    c("Iran", "Turkey", "Iraqi government, militias or extremists", "KRG, other or refused")),
  m_anfal = factor(case_when(nm(raw$s7_harm_fam_anfal) == 2 ~ "Family harmed in Anfal", nm(raw$s7_harm_fam_anfal) == 1 ~ "No family harm in Anfal"),
                   c("No family harm in Anfal", "Family harmed in Anfal")),
  m_arab = factor(case_when(nm(raw$s7_harm_fam_arabization) == 2 ~ "Family harmed by Arabization", nm(raw$s7_harm_fam_arabization) == 1 ~ "No family harm by Arabization"),
                  c("No family harm by Arabization", "Family harmed by Arabization")),
  m_war_life = factor(case_when(nm(raw$s6_iran_disrupt) >= 4 ~ "Iran war disrupted life to a large extent", nm(raw$s6_iran_disrupt) <= 3 ~ "Iran war disrupted life little or somewhat"),
                  c("Iran war disrupted life little or somewhat", "Iran war disrupted life to a large extent")),
  m_war_econ = factor(case_when(nm(raw$s6_iran_econ) >= 4 ~ "Iran war hit family economy to a large extent", nm(raw$s6_iran_econ) <= 3 ~ "Iran war hit family economy little or somewhat"),
                     c("Iran war hit family economy little or somewhat", "Iran war hit family economy to a large extent")),
  m_center = factor(urban_center, c("Outlying area", "Sub-district center")),
  m_week = week,
  m_order = factor(q_order, c("Sympathy first", "Similarity first")),
  m_usaally = factor(case_when(usa_ally >= 4 ~ "Thinks the US is a good ally", usa_ally == 3 ~ "Neutral on the US as an ally", usa_ally <= 2 ~ "Thinks the US is not a good ally"),
                     c("Thinks the US is not a good ally", "Neutral on the US as an ally", "Thinks the US is a good ally"))
)
d$m_harm <- factor(case_when(d$m_anfal == "Family harmed in Anfal" & d$m_arab == "Family harmed by Arabization" ~ "Both Anfal and Arabization",
                             d$m_anfal == "Family harmed in Anfal" ~ "Anfal only",
                             d$m_arab == "Family harmed by Arabization" ~ "Arabization only",
                             d$m_anfal == "No family harm in Anfal" & d$m_arab == "No family harm by Arabization" ~ "Neither"),
                   c("Neither", "Anfal only", "Arabization only", "Both Anfal and Arabization"))

# numeric versions for the correlates models (higher = more of the construct named)
d <- d %>% mutate(
  x_age = age, x_educ = educ_n, x_income_strain = income_strain, x_prayer = prayer,
  x_polint = nm(raw$s2_pol_interest), x_socmed = nm(raw$s2_social_media), x_intlnews = nm(raw$s2_follow_intl_news),
  x_voted = as.numeric(nm(raw$s2_voted_2025) == 2),
  x_kurdid = nm(raw$s3_id_kurd), x_iraqid = nm(raw$s3_id_iraqi), x_discrim = nm(raw$s3_discrim_kurd), x_fair = nm(raw$s3_fair_krg),
  x_belong = nm(raw$s3_belong_krg), x_contact = nm(raw$s3_contact_arabs), x_trust = nm(raw$s3_trust_arabs),
  x_anfal = as.numeric(nm(raw$s7_harm_fam_anfal) == 2), x_arab = as.numeric(nm(raw$s7_harm_fam_arabization) == 2),
  x_iran = nm(raw$s6_iran_disrupt), x_iraneco = nm(raw$s6_iran_econ)
)
d$x_anfal[is.na(nm(raw$s7_harm_fam_anfal))] <- NA; d$x_arab[is.na(nm(raw$s7_harm_fam_arabization))] <- NA
d$x_voted[is.na(nm(raw$s2_voted_2025))] <- NA

# ---------------------------------------------------------------- metadata used by every later script and the dashboard
OUTCOMES <- tribble(
  ~key,           ~label,                                         ~short,                     ~scale,    ~role,        ~dir,
  "orient",       "Pro-Israel orientation index",                 "Orientation index",        "sd",      "primary",    "Mean of control-standardized sympathy balance and Israel favorability. Higher = more toward Israel. Control mean 0, SD 1.",
  "sym_isr",      "Sympathy, Israelis vs Palestinians",           "Sympathy balance",         "-2 to +2","primary",    "-2 much more Palestinian, 0 equally, +2 much more Israeli. Don't know and no answer are missing.",
  "fav_isr",      "Favorability of Israel",                       "Israel favorability",      "0-10",    "primary",    "0 very unfavorable, 10 very favorable. No answer is missing.",
  "similar",      "Kurds and Palestinians are similar",           "Kurd-Palestinian similarity","1-5",   "mechanism",  "1 not at all, 5 to a very large extent. Don't know and no answer are missing.",
  "sh_pal",       "More sympathetic to Palestinians (share)",     "Pro-Palestinian",          "share",   "secondary",  "Share of all respondents answering somewhat or much more sympathetic to Palestinians. Don't know and no answer count as 0.",
  "sh_pal_strong","Much more sympathetic to Palestinians (share)","Strongly pro-Palestinian", "share",   "secondary",  "Share answering much more sympathetic to Palestinians.",
  "sh_equal",     "Equally sympathetic to both (share)",          "Equal sympathy",           "share",   "secondary",  "Share answering equally sympathetic to both sides.",
  "sh_isr",       "More sympathetic to Israelis (share)",         "Pro-Israeli",              "share",   "secondary",  "Share answering somewhat or much more sympathetic to Israelis.",
  "sh_dk",        "Don't know or no answer on sympathy (share)",  "Sympathy: DK or none",     "share",   "secondary",  "Share answering don't know or giving no answer.",
  "fav_isr_any",  "Israel rated above 0 (share)",                 "Any warmth toward Israel", "share",   "secondary",  "Share rating Israel 1-10 among respondents who gave a rating.",
  "fav_isr_ge5",  "Israel rated 5 or higher (share)",             "Israel neutral or favorable","share", "secondary",  "Share rating Israel 5-10 among respondents who gave a rating.",
  "fav_isr_rel",  "Israel relative to the other four countries",  "Israel vs other countries","points",  "secondary",  "Israel favorability minus the mean favorability of Turkey, Iran, Syria and the US (points on the 0-10 scale).",
  "sim_hi",       "Similar to a large or very large extent (share)","Similarity, large extent","share", "secondary",  "Share saying Kurds and Palestinians are similar to a large or very large extent, among those answering.",
  "usa_ally",     "The US is a good ally to the Kurds",           "US a good ally",           "1-5",     "spillover",  "1 strongly disagree, 5 strongly agree.",
  "fav_usa",      "Favorability of the US",                       "US favorability",          "0-10",    "spillover",  "0-10.",
  "fav_turkey",   "Favorability of Turkey",                       "Turkey favorability",      "0-10",    "spillover",  "0-10.",
  "fav_iran",     "Favorability of Iran",                         "Iran favorability",        "0-10",    "spillover",  "0-10.",
  "fav_syria",    "Favorability of Syria",                        "Syria favorability",       "0-10",    "spillover",  "0-10."
)

# moderators: key, label, timing (pre = asked before the passage), account it speaks to, pre-specified in the PAP or expectations
MODS <- tribble(
  ~key,        ~label,                                   ~timing, ~account,                        ~prespec,
  "m_anfal",   "Family harmed in Anfal",                 "post",  "Shared suffering",              "E6",
  "m_arab",    "Family harmed by Arabization",           "post",  "Shared suffering",              "",
  "m_harm",    "Family harm, Anfal and Arabization",     "post",  "Shared suffering",              "",
  "m_prayer",  "Prayer frequency",                       "pre",   "Religious solidarity",          "E7",
  "m_threat",  "Biggest threat to people like you",      "pre",   "Strategic calculation",         "E8",
  "m_trust",   "Trust in Arabs",                         "pre",   "Strategic calculation",         "E8",
  "m_contact", "Contact with Arabs",                     "pre",   "Strategic calculation",         "",
  "m_usaally", "US as an ally to the Kurds",             "post",  "Strategic calculation",         "E8",
  "m_kurdid",  "Importance of Kurdish identity",         "pre",   "Kurdish national identity",     "",
  "m_iraqid",  "Importance of Iraqi identity",           "pre",   "Kurdish national identity",     "",
  "m_discrim", "Treated differently as a Kurd",          "pre",   "Grievance and treatment",       "",
  "m_fair",    "Fair treatment in the KRG",              "pre",   "Grievance and treatment",       "",
  "m_belong",  "Belonging to the KRG",                   "pre",   "Grievance and treatment",       "",
  "m_party",   "Party attachment",                       "pre",   "Politics and information",      "",
  "m_voted",   "Voted in 2025",                          "pre",   "Politics and information",      "",
  "m_polint",  "Interest in politics",                   "pre",   "Politics and information",      "",
  "m_socmed",  "Social media use",                       "pre",   "Politics and information",      "",
  "m_intlnews","International news",                     "pre",   "Politics and information",      "",
  "m_war_life",    "Iran war disrupted life",                "post",  "Iran war exposure",             "",
  "m_war_econ", "Iran war hit family economy",            "post",  "Iran war exposure",             "",
  "m_age",     "Age",                                    "pre",   "Demographics",                  "",
  "m_educ",    "Education",                              "pre",   "Demographics",                  "",
  "m_income",  "Household income",                       "pre",   "Demographics",                  "",
  "m_gov",     "Governorate",                            "pre",   "Place and context",             "",
  "m_center",  "Sub-district center or outlying area",   "pre",   "Place and context",             ""
)
MODS$levels <- lapply(MODS$key, function(k) levels(d[[k]]))
stopifnot(all(MODS$key %in% names(d)))

# controls pre-specified in the PAP and available here: age, education, prayer, Kurdish identity, political interest, family Anfal harm, governorate
COVARS <- c("age", "m_educ", "m_prayer", "m_kurdid", "m_polint", "m_anfal", "m_gov")

# covariate handling from the PAP: missing numeric -> sample mean + indicator, missing factor -> own level
prep_covars <- function(dat, covars = COVARS) {
  for (v in covars) {
    if (is.factor(dat[[v]])) {
      if (anyNA(dat[[v]])) { dat[[v]] <- addNA(dat[[v]]); levels(dat[[v]])[is.na(levels(dat[[v]]))] <- "Missing" }
    } else if (anyNA(dat[[v]])) {
      dat[[paste0("miss_", v)]] <- as.integer(is.na(dat[[v]])); dat[[v]][is.na(dat[[v]])] <- mean(dat[[v]], na.rm = TRUE)
    }
  }
  dat
}
cov_terms <- function(dat, covars = COVARS) c(covars, grep("^miss_", names(dat), value = TRUE))

saveRDS(list(d = d, OUTCOMES = OUTCOMES, MODS = MODS, COVARS = COVARS, ARM_LEVELS = ARM_LEVELS, ARM_LABELS = ARM_LABELS, ARM_TEXT = ARM_TEXT),
        "krg_analysis.rds")
cat("prepared:", nrow(d), "respondents,", ncol(d), "variables\n")
