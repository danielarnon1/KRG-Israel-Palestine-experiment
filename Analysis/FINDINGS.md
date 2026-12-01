# Duke KRG Survey 2026: main findings (2026-12-01)

Source: `../Survey/KRG_survey.dta`, Module 6 analysis subset, N = 1,781 face-to-face interviews in Erbil (604), Duhok (510) and Sulaymaniyah (667), 26 Oct to 16 Nov 2026. Unweighted: the file has no survey weights, gender or interviewer ID. Expectations and outcome definitions were written before any effect was estimated (`00_expectations.md`). Open `dashboard.html` (built by `07_dashboard_data.R`) to explore everything below.

## Design as launched

Four arms, randomized by the tablet: control (477), strategic "Israel backed Kurdish independence in 2017" (416), religious "shared Muslim identity" (455), suffering "shared state persecution" (433). One sentence read aloud, then sympathy (Israelis vs Palestinians), similarity of Kurds and Palestinians, and a 0-10 favorability battery (Israel, Turkey, Iran, Syria, US). This differs from the pre-analysis plan (no conjoint, no Baathist arm, no genocide/statehood/"closer relationship" items); hypotheses were re-mapped to the arms that exist.

## 1. Where Kurds stand

- 84.6% are more sympathetic to the Palestinians (71.4% "much more"), 3.4% to the Israelis, 7.6% gave no answer. Those who skipped the sympathy item rate Israel higher (1.9 vs 0.9 on 0-10), so the pro-Israeli share is better read as a range, 3.4% to 11.0%.
- Israel is the lowest-rated of five countries: mean 1.0 (Turkey 1.5, Syria 2.0, Iran 2.0, US 3.2); 74% rate it 0. 26% give it some warmth.
- Only 23% think Kurds and Palestinians are similar to a large extent. 46% agree the US is a good ally to the Kurds.
- Sulaymaniyah is the least warm toward Israel (mean 0.5 vs 1.3 in Erbil and Duhok).

## 2. Can a sentence move opinion? Mostly no

ITT effects on the orientation index (control SDs, no controls): strategic +0.04 [-0.10, 0.18], religious -0.12 [-0.25, 0.00], suffering -0.02 [-0.16, 0.12]. Effects larger than about 0.25 SD are ruled out; most are statistically within +/-0.2 SD (TOST). Nothing passes BH q < .10 in its family.

- The religious passage lowers Israel favorability (-0.13 SD, p = .03, q = .18) and "any warmth" (-7.9 pp, q = .07), but it also lowers ratings of the US, Turkey and Iran. Any passage lowers several country ratings by a similar amount; the Israel-relative outcome does not move.
- Manipulation check failed: perceived similarity does not rise after the suffering or religious passage.
- Exposure was brief (median 4.8 s on screen, 22% under 3 s, 8.2 s in Erbil vs 3.8 s in Duhok). Among longer readers effects grow (similarity +0.15 to +0.29 SD at 10+ s; "much more" pro-Palestinian +0.29 SD for suffering). Reading time is not randomized, so this is descriptive.
- Randomization is acceptable (omnibus p = .08; KRG belonging slightly higher in passage arms, added as a control). The arms do not move the post-passage moderators. Lee bounds are narrow; results are robust to covariates, sub-district clustering, randomization inference and ordered logit.

## 3. For whom: nobody

0 of 162 joint heterogeneity tests pass q < .10. A permutation check (arm labels shuffled) gives p < .05 in 6.8% of joint tests, so the test is not conservative. The pre-specified interactions (Anfal x suffering, prayer x religious, threat/trust/US-ally x strategic) are all null.

## 4. What goes with attitudes (association)

All characteristics modelled together explain 8-15% of variance; out-of-sample R^2 is 7.5% for the index. Passing the joint test (q < .10) for the index: education (university/institute +0.29 SD), thinking the US is a good ally (+0.20), and importance of Kurdish identity (-0.28, the opposite of expectation E11a). Family harm from Arabization leans toward Israel (+0.15, q = .12; sympathy q = .07). Prayer goes with perceived similarity to Palestinians (+0.26, p = .035), not with sympathy or favorability. Trust in Arabs is unrelated to anything (71% distrust Arabs). Iran-war hardship is not reliably related once the rest is held constant.

Block shares of explained variance (Shapley, cluster-bootstrap SEs): solidarity blocks (harm, prayer) 1.7 points vs strategic block 1.6 points for the index; for Israel relative to other countries strategy 3.2 vs solidarity 1.0; for similarity 2.9 vs 2.1. Intervals overlap throughout.

## 5. Does solidarity trump strategy?

As persuasion neither wins, because neither moves opinion (strategic + suffering = +0.02 SD, p = .87). As correlates it is close to a draw. Solidarity-related traits go with perceived similarity rather than with stance; the strategic variable that matters is the view of the US, not distrust of Arabs or Iran. No moderator names the conditions under which one frame beats the other.

## Cautions

Floors (74% at 0 on Israel; 71% "much more" Palestinian). Social desirability on Israel items (face-to-face, politically sensitive; see the skip-rate pattern). Brief exposure. No weights, gender or interviewer ID. Palestinians are measured only relatively (sympathy) and through similarity. Family harm, the US-ally item and the Iran-war items come after the passage (arms do not move them). Missing answers on covariates use own-level dummies; those dummies are excluded from the joint tests.

## Files

`00_prepare.R` recoding; `01` randomization and quality; `02` effects; `03` heterogeneity (+ calibration); `04` correlates; `05` descriptives; `06_scorecard.R` verdicts; `07_dashboard_data.R` builds `dashboard.html` from `dashboard_template.html`; `lib.R` shared estimators. Run from this folder with Rscript in that order.
