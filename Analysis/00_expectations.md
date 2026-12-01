# Expectations written before looking at treatment effects

Written 2026-12-01, after checking randomization, outcome distributions (pooled across arms) and item non-response, and before estimating any treatment effect or any outcome-on-covariate association.

## What was launched, and how it differs from the plan

The pre-analysis plan (28 Sep 2026) describes a paired-profile conjoint plus a three-arm priming experiment with Baathist/solidarity statements and a Pro-Palestine Index built from four items (sympathy, genocide, statehood, "closer relationship with Israel"). The data we received (`KRG_survey.dta`, Module 6 subset, N = 1,781) holds a different, simpler experiment:

| Arm | Passage read aloud before the outcome items | N |
|---|---|---|
| 1 Control | none | 477 |
| 2 Strategic | "In 2017 Israel was one of the few countries that openly supported Kurdish independence ..." | 416 |
| 3 Religious | "Kurds in Iraq and Palestinians share a religious identity, since most people on both sides are Muslim." | 455 |
| 4 Suffering | "Kurds in Iraq and Palestinians share a historical experience: both peoples faced state persecution while seeking self-determination." | 433 |

So the launched experiment is the three-account horse race from the research question (strategic alliance vs shared suffering vs religious solidarity) as a single-factor design. The conjoint, the Baathist enemy-of-enemy statement (H9–H10), the genocide/statehood/"closer relationship" items (Y3–Y5), Islamist-party moderators (23 respondents) and gender are not in this file. Hypotheses are therefore re-mapped to the arms that exist; the mapping is explicit below. The plan's confirmatory hypotheses that cannot be tested are not tested.

## Outcomes, fixed before estimation

All outcomes are measured after the passage. Direction labels are fixed here.

| Key | Item | Coding | Role |
|---|---|---|---|
| `sym_isr` | Sympathy: Israelis vs Palestinians | s6_sympathy − 3, so −2 = much more Palestinian, +2 = much more Israeli; don't know / no answer = missing | Primary component |
| `fav_isr` | Favorability of Israel | 0–10, higher = more favorable; no answer = missing | Primary component |
| `orient` | Pro-Israel orientation index | mean of the control-standardized `sym_isr` and `fav_isr`; control mean 0, SD 1 | Primary (headline) |
| `similar` | Kurds and Palestinians are similar | 1–5, higher = more similar | Mechanism for the solidarity arms |
| shares | pro-Palestinian (1–2), strongly pro-Palestinian (1), equal (3), pro-Israeli (4–5), don't know/no answer | 0/1 on the full sample, mutually exclusive | Secondary, avoids selection on answering |
| `fav_isr_any`, `fav_isr_ge5`, `fav_isr_rel` | Israel > 0; Israel ≥ 5; Israel minus the mean of the four other countries | | Secondary, because 74% rate Israel 0 |
| `fav_usa`, `fav_turkey`, `fav_iran`, `fav_syria`, `usa_ally` | spillover / placebo outcomes | | Secondary |

## Expectations

Signs are for the pro-Israel orientation index (positive = toward Israel). Tests are two-sided. BH q < .10 within a family is the threshold for "supported", as in the other projects.

| ID | Account | Prediction | Family |
|---|---|---|---|
| E1 | Strategic alliance | Strategic arm raises `orient` and `fav_isr` and moves `sym_isr` toward Israelis | primary |
| E2 | Shared suffering | Suffering arm lowers `orient` (toward Palestinians) | primary |
| E3 | Religious solidarity | Religious arm lowers `orient` | primary |
| E4 | Mechanism | Suffering and Religious arms raise `similar`; Strategic arm does not | mechanism |
| E5 | Strategy vs solidarity | If solidarity trumps strategy, the solidarity effects are larger in absolute size than the strategic effect: \|b_strategic\| < \|b_suffering\| and \|b_strategic\| < \|b_religious\|. Tested as b_strategic + b_suffering = 0 and b_strategic + b_religious = 0 | primary contrast |
| E6 | Heterogeneity (plan H12/H14) | Suffering effect is larger among respondents with a family member harmed in Anfal | pre-specified |
| E7 | Heterogeneity (plan H13) | Religious effect is larger among respondents who pray several times a day | pre-specified |
| E8 | Heterogeneity (H17 extended) | Strategic effect is larger among respondents who name an Arab-dominated actor (federal government, militias, extremists) or Iran as the main threat, who distrust Arabs, and who do not think the US is a good ally | theory-motivated |
| E9 | Observational (H15) | Prayer frequency is associated with more pro-Palestinian attitudes | correlates |
| E10 | Observational (H16) | Anfal harm: no direction pre-registered | correlates |
| E11 | Observational (H17) | Stronger Kurdish identity, distrust of Arabs, and naming Arab-dominated actors as the main threat are associated with more pro-Israel attitudes | correlates |

All other heterogeneity and correlate tests are exploratory and reported with BH correction within defined families.

## Design features that shape interpretation (known before analysis)

1. **Floor.** Israel is rated 0 by 74% of respondents and sympathy is "much more Palestinian" for 71%. Effects in the pro-Israel direction have little room, so effects on the continuous scales may be small even if the passages matter at the margin, and the share outcomes matter.
2. **Short exposure.** Time on the passage is a median 4.8 seconds in every arm despite different passage lengths, and 22% are under 3 seconds. ITT is primary; compliance is treated as a sensitivity analysis, because time on screen is post-treatment.
3. **Differential non-response.** Refusal on the Israel favorability item is 4.0% in control and about 2% in the passage arms. Outcomes are analysed on the full sample where possible, and Lee bounds are reported for the scale outcomes.
4. **Order of modules.** Anfal and Arabization harm (Module 7) are asked after the passage. They are used as moderators only after testing whether the arms change reported harm.
5. **No weights, no gender, no enumerator ID.** Descriptives are unweighted sample statements, not population estimates. Experimental effects are sample average effects.
