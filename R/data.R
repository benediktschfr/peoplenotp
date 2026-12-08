#' Custom color palettes
#'
#' @description
#' A collection of hand-picked, coordinated color palettes.
#' These palettes are specifically designed for high-contrast, publication-ready
#' data visualizations. Each palette has 7 colors to accommodate datasets with
#' more categorical levels. Used in Chapters 8 and 9 of the book (plot colors).
#'
#' @format A named list containing 9 vectors. Each vector contains 7 named hex color codes:
#' \describe{
#'   \item{maritime}{Dark blues contrasted with warm terracotta, rounded out by kelp green and soft sand.}
#'   \item{botanical}{Earthy greens and deep berry tones, balanced with soft rose and sage.}
#'   \item{nordic}{Teal (petrol) and crimson, grounded by deep pine and light linen.}
#'   \item{azure_coral}{Bright azure blue and fresh coral red, with deep navy and soft peach.}
#'   \item{eucalyptus}{Eucalyptus green and raspberry red, accented by dark fir and light cream.}
#'   \item{aegean}{Modern Mediterranean look with ocean blue and sand tones, deepened by dark sea and cloud white.}
#'   \item{oasis}{Strong teal and grapefruit contrast, extended with deep midnight blue and soft peach.}
#'   \item{iris_copper}{Elegant cornflower blue and copper, enriched with aubergine and warm sand.}
#'   \item{chatsworth}{Muted heritage tones: cyanotype blue, herbarium brown, old kitchen khaki and passageway pink.}
#' }
#'
#' @family theme and palettes
#' @seealso [peoplenotp_palettes] for the palette of each plot element, and the
#'   `palette` argument of [plot.pnp_individual_certainty()].
#'
#' @examples
#' names(custom_palettes)
#' custom_palettes$oasis
"custom_palettes"


#' Simulated Thesis Writing Progress Data
#'
#' @description
#' Simulated data of 10,000 writers, each measured twice (`"Before"` and
#' `"After"`) in long format: the number of words written. More words are
#' better. The data are generated in `data-raw/datasets.R` with
#' `set.seed(1775575805)`. Used in Chapter 1 of the book.
#'
#' @details
#' Data generating process: baseline words are normal with mean 600 and
#' SD 150; the true individual change is normal with mean 20 and SD 50; the
#' value after is baseline plus change. Values are continuous and are not
#' rounded or bounded (observed range about 27 to 1,244 words), although real
#' word counts are non-negative integers. The book uses a Minimal Important
#' Difference of 100 words. There are no missing values.
#'
#' @format A tibble with 20,000 rows (10,000 individuals x 2 waves) and 3
#'   variables:
#' \describe{
#'   \item{id}{Participant identifier, integer, 1 to 10000.}
#'   \item{time}{Factor with levels `"Before"` and `"After"`.}
#'   \item{words_written}{Words written at that time point, numeric. Higher is
#'     better.}
#' }
#'
#' @source Simulated, see `data-raw/datasets.R`.
#'
#' @examples
#' head(thesis)
"thesis"

#' Simulated Imposter Syndrome Study: The "Own Your Code" Intervention
#'
#' @description
#' Simulated pre and post imposter syndrome scores of 50 junior developers in
#' a fictional data science bootcamp. Lower scores are better. The data are
#' generated in `data-raw/datasets.R` with `set.seed(1775576764)`. Used in
#' Chapter 2 of the book.
#'
#' @details
#' In the fictional 12-week bootcamp "DataNinjas", a 4-week resilience and
#' mentorship program called "Own Your Code" was introduced. Imposter syndrome
#' is measured on a fictional scale from 0 to 100, where higher values mean
#' stronger feelings of being a fraud, so lower is better.
#'
#' Data generating process: pre scores are normal with mean 70 and SD 10; the
#' true change is normal with mean -15 and SD 12; post is pre plus change. All
#' scores are clipped to the range 0 to 100 (no observed score is at a bound;
#' observed range 3.4 to 91.9). The observed means are 70.3 (pre) and 53.2
#' (post). There is a single group, there are no missing values, and the data
#' do not support causal claims about the program.
#'
#' @format A tibble with 100 rows (50 individuals x 2 waves) and 3 variables:
#' \describe{
#'   \item{id}{Participant identifier, integer, 1 to 50.}
#'   \item{measurement}{Character, `"pre"` (before) or `"post"` (after the
#'     program). Not a factor.}
#'   \item{imposter_score}{Imposter syndrome score, 0 to 100. Lower is
#'     better.}
#' }
#'
#' @source Simulated, see `data-raw/datasets.R`.
#'
#' @examples
#' head(imposter)
"imposter"

#' Simulated Frozen Shoulder Flexion Data
#'
#' @description
#' Simulated maximum active shoulder flexion (degrees) of 50 patients with
#' frozen shoulder (adhesive capsulitis), measured before (`"Pre"`) and after
#' (`"Post"`) physical therapy. Higher values are better. The data are
#' generated in `data-raw/datasets.R` with `set.seed(1775578562)`. Used in
#' Chapter 3 of the book and again in Chapter 12.
#'
#' @details
#' **Clinical context.** The book uses a Minimal Important Difference (MID) of
#' 15 degrees: an improvement of at least 15 degrees counts as meaningful.
#' Flexion is measured with a universal goniometer; the physical range is
#' about 0 to 180 degrees.
#'
#' **Reliability.** A test-retest reliability (ICC) of 0.90 is assumed. It
#' gives the standard error of the difference, which serves as measurement
#' error (sigma) in the Bayesian engine:
#' \deqn{S_{diff} = sd(pre) \times \sqrt{2 \times (1 - r_{xx})}}
#'
#' **Data generating process.** Baseline flexion is normal with mean 90 and
#' SD 15; the true change per patient is normal with mean 20 and SD 12; post
#' is baseline plus change. Values are not bounded (observed range 56 to 161
#' degrees; means 90.8 pre and 112 post). There is a single arm and there are
#' no missing values, so the data do not support a causal reading of the
#' change.
#'
#' @format A tibble with 100 rows (50 patients x 2 waves) and 3 variables:
#' \describe{
#'   \item{id}{Patient identifier, integer, 1 to 50.}
#'   \item{time}{Factor with levels `"Pre"` and `"Post"`.}
#'   \item{flexion}{Maximum active shoulder flexion in degrees. Higher is
#'     better.}
#' }
#'
#' @source Simulated, see `data-raw/datasets.R`.
#'
#' @examples
#' head(shoulder)
"shoulder"

#' Simulated PHQ-9 Depression Scale Data
#'
#' @description
#' Simulated item responses and sum scores of the Patient Health
#' Questionnaire-9 (PHQ-9) for 150 patients, before (`"pre"`) and after
#' (`"post"`) a clinical intervention. Lower scores are better. The data are
#' generated in `data-raw/datasets.R` with `set.seed(20261208)`. Used in
#' Chapter 3 of the book (described again in Chapter 4). The true latent
#' values and item parameters are in [phq_9_truth].
#'
#' @details
#' **Scoring.** The PHQ-9 has nine items, each scored 0 (not at all), 1
#' (several days), 2 (more than half the days) or 3 (nearly every day) for the
#' last two weeks. The sum score `phq_9` ranges from 0 to 27; higher scores
#' mean more severe depressive symptoms, so lower is better. The observed sum
#' scores range from 3 to 26 before and from 0 to 25 after the intervention;
#' the mean falls from 16.1 (SD 5.2, pre) to 10.0 (SD 6.8, post). Eleven
#' patients score 0 after the intervention.
#'
#' **Data generating process.** The items follow a graded response model with
#' slopes from 0.8 to 2.0 and spread thresholds; item 9 is rarely endorsed.
#' The item parameters are stylized and are not estimates for the real PHQ-9.
#' Latent baseline severity (theta) is normal with mean 0 and SD 1, so the
#' latent unit is one baseline SD. The true change is normal with mean -1.5
#' and SD 1.1, independent of baseline; 14 patients (9.3%) get worse on the
#' latent scale. Every response category is observed for every item at both
#' occasions: the script starts at seed 20261208 and would take the next seed
#' if this check failed (20261208 passes). There is a single group and there
#' are no missing values (every patient has both waves).
#'
#' @format A tibble with 300 rows (150 patients x 2 waves) and 12 variables:
#' \describe{
#'   \item{id}{Patient identifier, integer, 1 to 150.}
#'   \item{time}{Factor with levels `"pre"` and `"post"`.}
#'   \item{item_1 to item_9}{Item responses, numeric, 0 to 3.}
#'   \item{phq_9}{Sum score of the nine items, 0 to 27. Lower is better.}
#' }
#'
#' @source Simulated, see `data-raw/datasets.R`.
#'
#' @examples
#' head(phq_9)
"phq_9"

#' True Values Behind the Simulated PHQ-9 Data
#'
#' @description
#' Simulated true latent values and item parameters behind [phq_9], from the
#' same run of `data-raw/datasets.R` (`set.seed(20261208)`). They let you check
#' an IRT analysis of `phq_9` against the values that generated the data.
#'
#' @details
#' The latent scale is the baseline SD: `theta_pre` is drawn from a normal
#' distribution with mean 0 and SD 1, the change from a normal distribution
#' with mean -1.5 and SD 1.1. In the graded response model,
#' \eqn{P(X \ge k \mid \theta) = 1 / (1 + \exp(-a(\theta - b_k)))}; in the
#' slope-intercept form used by \pkg{mirt}, \eqn{d_k = -a b_k}. The true change
#' in points is the difference of the test characteristic curve (the expected
#' sum score, computed with the true item parameters) at `theta_post` and at
#' `theta_pre`; it is not the difference of observed sum scores. Across the
#' 150 patients the true change in points has mean -6.3; 91 patients improve by
#' more than 5 points and 1 gets worse by more than 5 points.
#'
#' @format A list with two tibbles:
#' \describe{
#'   \item{persons}{150 rows, one per patient: `id` (integer, matches
#'     `phq_9$id`), `theta_pre` and `theta_post` (true latent severity),
#'     `change_latent` (`theta_post - theta_pre`) and `change_points` (true
#'     change in expected PHQ-9 points). Lower is better.}
#'   \item{items}{9 rows, one per item: `item` (`"item_1"` to `"item_9"`),
#'     `a` (slope), `b1` to `b3` (thresholds, IRT form) and `d1` to `d3`
#'     (intercepts, slope-intercept form).}
#' }
#'
#' @source Simulated, see `data-raw/datasets.R`.
#'
#' @examples
#' phq_9_truth$items
#' summary(phq_9_truth$persons$change_points)
"phq_9_truth"


#' Simulated Emotional Exhaustion Inventory (EEI) Data
#'
#' @description
#' Simulated longitudinal data of 60 people in a trial with two arms (30 on a
#' waitlist, 30 in an intervention), measured with the Emotional Exhaustion
#' Inventory (EEI). Lower scores are better. The data are generated in
#' `data-raw/datasets.R` with `set.seed(1776172078)`. Used in Chapter 5 of the book.
#' 13 of the book.
#'
#' @details
#' The EEI ranges from 0 to 100; higher scores mean more burnout, so lower is
#' better. The book uses a Minimal Important Difference (MID) of 10 points, so
#' the Region of Practical Equivalence (ROPE) is `[-10, 10]`: a reduction of
#' more than 10 points is an improvement, an increase of more than 10 points
#' a deterioration.
#'
#' **Waves.** The number of waves differs between people. The waitlist group
#' is measured at weeks 0, 4, 8 and 12 (4 rows each, 120 in total). The
#' intervention group is measured weekly from week 0 up to a maximum week
#' drawn between 2 and 6 (3 to 7 rows each, 141 in total).
#'
#' **Data generating process.** Each person has an individual intercept
#' (normal, mean 75, SD 8) and slope (normal, mean -1 point per week, SD 0.5);
#' the intervention group has an additional individual slope (mean -2.5, SD 1)
#' per week. Measurement error is normal with SD 3. Scores are clipped to 0 to
#' 100 (observed range 37.6 to 95.2). There are no missing values within the
#' planned waves.
#'
#' @format A tibble with 261 rows and 4 variables:
#' \describe{
#'   \item{id}{Participant identifier, integer, 1 to 60 (1 to 30 intervention,
#'     31 to 60 waitlist).}
#'   \item{group}{Factor with levels `"Waitlist"` and `"Intervention"`.}
#'   \item{time_weeks}{Weeks since baseline (numeric), see Details for the
#'     schedules.}
#'   \item{eei}{Emotional Exhaustion Inventory score, 0 to 100. Lower is
#'     better.}
#' }
#'
#' @source Simulated, see `data-raw/datasets.R`.
#'
#' @examples
#' head(burnout)
"burnout"


#' Simulated Morning Energy and Espresso Data
#'
#' @description
#' Simulated morning energy scores of 50 people over 4 weeks (weeks 0 to 3),
#' with an intervention that starts in week 2, together with age and habitual
#' espresso consumption. Higher energy is better. The data are generated in
#' `data-raw/datasets.R` with `set.seed(2294)`, a seed chosen by a documented
#' search (see the comment in the script). Used in Chapter 6 of the book.
#'
#' @details
#' There is a single arm: espresso is a moderator of the change, not a
#' treatment. The energy score is read as a 0 to 100 scale (higher is better);
#' observed values range from 12.4 to 70.5. The book uses a Minimal Important
#' Difference (MID) of 5 points, so the ROPE is `[-5, 5]`.
#'
#' **Data generating process.** The generator in the script does the
#' following for every person i and week:
#' * Baseline energy is `60 - 0.5 * age - 1.5 * espresso + u0`, with `u0`
#'   normal (mean 0, SD 8).
#' * From week 2 on (`is_post = 1`) the true effect `12 - 3 * espresso + u1`
#'   is added, with `u1` normal (mean 0, SD 1). So the true effect is 12
#'   points for 0 cups, 9 for 1, 6 for 2, 3 for 3 and 0 for 4 cups: people
#'   with 0 to 2 cups improve by more than the MID, people with 3 or 4 cups
#'   do not.
#' * Measurement noise is normal with SD 4.
#'
#' Age is uniform between 20 and 60 (rounded), and espresso is drawn uniformly
#' from 0 to 4 cups (observed counts: 17, 9, 7, 6 and 11 people for 0 to 4).
#' The true effects and individual deviations are not part of the data. There
#' are no missing values.
#'
#' @format A tibble with 200 rows (50 people x 4 weeks) and 6 variables:
#' \describe{
#'   \item{id}{Person identifier, integer, 1 to 50.}
#'   \item{age}{Age in years (21 to 60).}
#'   \item{espresso}{Habitual espresso cups per day, integer, 0 to 4.}
#'   \item{week}{Week of measurement, 0, 1, 2 or 3.}
#'   \item{is_post}{Intervention phase: 0 for weeks 0 and 1, 1 for weeks 2 and
#'     3.}
#'   \item{morning_energy}{Observed morning energy score including
#'     measurement noise. Higher is better.}
#' }
#'
#' @source Simulated, see `data-raw/datasets.R`.
#'
#' @examples
#' head(espresso)
"espresso"


#' Simulated Single-Case Data for Misophonia Treatment
#'
#' @description
#' Simulated daily misophonia trigger severity of one patient over 30 days in
#' an A-B design (baseline, then therapy). Lower severity is better. The data
#' are generated in `data-raw/datasets.R` with `set.seed(1775673111)` (the same
#' seed as [man_on_fire]). Used in Chapter 7 of the book.
#'
#' @details
#' Severity is bounded between 0 (no distress) and 60 (extreme distress);
#' lower is better. The book uses a Minimal Important Difference of 10 points.
#'
#' **Data generating process.**
#' * Baseline (days 1 to 10): severity rises by 1.5 points per day from an
#'   intercept of 25 (sensitization).
#' * Therapy (days 11 to 30): from the level of day 10 the severity falls by
#'   2 points per day.
#' * Errors follow an AR(1) process with autocorrelation 0.3 and innovation SD
#'   4. Scores are clipped to 0 to 60 (the last days are at 0; observed range
#'   0 to 46.3).
#'
#' There is one patient and there are no missing values.
#'
#' @format A tibble with 30 rows and 3 variables:
#' \describe{
#'   \item{day}{Day of the study, integer, 1 to 30.}
#'   \item{phase}{Character, `"Baseline"` (days 1 to 10) or `"Therapy"` (days
#'     11 to 30).}
#'   \item{severity_score}{Daily distress level on encountering the trigger,
#'     0 to 60. Lower is better.}
#' }
#'
#' @source Simulated, see `data-raw/datasets.R`.
#'
#' @examples
#' head(misophonia)
"misophonia"


#' Simulated Single-Case A-B-A-B Design for Erythromelalgia
#'
#' @description
#' Simulated daily pain of one patient over 40 days in an A-B-A-B withdrawal
#' design (four phases of 10 days). Lower pain is better. The data are
#' generated in `data-raw/datasets.R` with `set.seed(1775673111)` (the same
#' seed as [misophonia]). Used in Chapter 7 of the book.
#'
#' @details
#' The fictional patient has treatment-resistant erythromelalgia ("Man-on-Fire
#' Syndrome", Nav1.7 sodium channel mutation) and receives an experimental
#' topical Nav1.7 blocker in an individual compassionate use trial (N = 1).
#' Pain is bounded between 0 (no pain) and 100 (worst imaginable pain); lower
#' is better. The book uses a Minimal Important Difference of 20 points.
#'
#' **Data generating process.** The true level is 80 in phase A1 (baseline),
#' 35 in B1 (intervention), 85 in A2 (withdrawal, with a rebound above the
#' first baseline) and 30 in B2 (re-intervention). Errors follow an AR(1)
#' process with autocorrelation 0.4 and innovation SD 8. Scores are clipped to
#' 0 to 100 (observed range 3.5 to 99.8). There is one patient and there are
#' no missing values. The patient knows when the gel is applied, so the data
#' do not separate the drug effect from expectation.
#'
#' @format A tibble with 40 rows and 3 variables:
#' \describe{
#'   \item{day}{Day of the study, integer, 1 to 40.}
#'   \item{phase}{Factor with levels `"A1"` (baseline), `"B1"`
#'     (intervention), `"A2"` (withdrawal) and `"B2"` (re-intervention), 10
#'     days each.}
#'   \item{pain_score}{Daily pain severity, 0 to 100. Lower is better.}
#' }
#'
#' @source Simulated, see `data-raw/datasets.R`.
#'
#' @examples
#' head(man_on_fire)
"man_on_fire"


#' Simulated Return-to-Work Data (Sickness Absence)
#'
#' @description
#' Simulated counts of monthly sick days of 50 employees over 6 months.
#' Fewer sick days are better. The data are generated in `data-raw/datasets.R`
#' with `set.seed(1775731636)`. Used in Chapter 8 of the book, to show
#' negative binomial models for overdispersed counts with an upper bound.
#'
#' @details
#' **Data generating process.** On the log scale, the expected number of sick
#' days is `log(12)` in month 1 and falls on average by a factor of 0.80 per
#' month (20 percent per month). Individual random intercepts (SD 0.15) and
#' random slopes (SD 0.20) let employees start at different levels and recover
#' at different speeds. Counts are drawn from a negative binomial distribution
#' with mean mu and `size = 2` (strong overdispersion) and capped at the upper
#' bound of 31 days per month (7 of 300 values are at the bound). The observed
#' mean falls from 12.2 days in month 1 to 7.5 in month 6. The book uses a
#' Minimal Important Difference of 2 days per month. There is one group and
#' there are no missing values.
#'
#' @format A tibble with 300 rows (50 employees x 6 months) and 4 variables:
#' \describe{
#'   \item{id}{Employee identifier, integer, 1 to 50.}
#'   \item{month}{Month of observation, integer, 1 to 6.}
#'   \item{time}{`month - 1` (numeric, 0 to 5), so that 0 is the first month.}
#'   \item{sick_days}{Number of sick days in that month, count from 0 to 31.
#'     Lower is better.}
#' }
#'
#' @source Simulated, see `data-raw/datasets.R`.
#'
#' @examples
#' head(return_to_work)
"return_to_work"


#' Simulated Multivariate Athlete Performance Data
#'
#' @description
#' Simulated strength and performance anxiety of 60 athletes, each measured 3
#' times before (`phase = 0`) and 3 times after (`phase = 1`) a training camp.
#' Higher strength is better; lower anxiety is better. The data are generated
#' in `data-raw/datasets.R` with `set.seed(1775757656)` (using
#' `faux::rnorm_multi()`). Used in Chapter 9 of the book, for joint
#' (two-outcome) certainty.
#'
#' @details
#' The camp aims to raise strength and lower anxiety, so the two outcomes
#' have opposite directions (`better_is = c("higher", "lower")`). The book
#' uses Minimal Important Differences of 20 for strength and 15 for anxiety
#' (anxiety on a 0 to 100 scale).
#'
#' **Data generating process.**
#' * Each athlete has a true camp effect on strength (mean +30, SD 18) and on
#'   anxiety (mean -20, SD 12). The generator draws the two effects with a
#'   correlation of -0.75, so athletes who lose more anxiety tend to gain more
#'   strength. In the data, the correlation of the two person-level changes
#'   (mean after minus mean before, over the 3 replicates) is about -0.80.
#' * Baselines are normal (strength: mean 180, SD 10; anxiety: mean 60, SD 5).
#' * Each measurement adds noise (SD 8 for strength, SD 4 for anxiety), which
#'   is why replicates are needed to separate true differences from noise.
#'
#' Scores are not clipped (observed strength 141 to 267, anxiety 8 to 77).
#' The true effects are not part of the data. There is one group and there
#' are no missing values.
#'
#' @format A tibble with 360 rows (60 athletes x 2 phases x 3 replicates) and
#'   5 variables:
#' \describe{
#'   \item{id}{Athlete identifier, integer, 1 to 60.}
#'   \item{phase}{Numeric, 0 (before the camp) or 1 (after the camp).}
#'   \item{measurement}{Replicate within the phase, integer, 1, 2 or 3.}
#'   \item{strength}{Observed physical strength, including measurement noise.
#'     Higher is better.}
#'   \item{anxiety}{Observed performance anxiety, including measurement
#'     noise. Lower is better.}
#' }
#'
#' @source Simulated, see `data-raw/datasets.R`.
#'
#' @examples
#' head(athletes)
"athletes"


#' Simulated Post-Cardiac Rehabilitation Data (Missing At Random)
#'
#' @description
#' Simulated weekly physical activity of 90 patients after a myocardial
#' infarction over a 12-week rehabilitation program, with missing values that
#' depend on a baseline covariate (Missing At Random, MAR). Higher activity is
#' better. The data are generated in `data-raw/datasets.R` with
#' `set.seed(1775825526)`. Used in Chapter 10 of the book.
#'
#' @details
#' **Data generating process.** Each patient has a baseline cardiac
#' self-efficacy score (`efficacy`, normal, mean 50, SD 15), an intercept
#' (normal, mean 45, SD 10 minutes) and a slope (normal, mean -1.5, SD 2.5
#' minutes per week). Weekly activity is
#' `intercept + (slope + 0.05 * efficacy) * week` plus noise (SD 8), floored at
#' 0. Because the average of `0.05 * efficacy` is 2.5, the average weekly
#' change is positive: activity rises on average (observed mean about 46
#' minutes in week 1 and 61 in week 12) and individual trajectories fan out
#' over time; it does not decay.
#'
#' **Missing data.** From week 5 on, every observation of a patient with
#' `efficacy < 45` is set to missing with probability 0.8 (independently by
#' week), so gaps are not necessarily permanent. Missingness therefore
#' depends on an observed variable (MAR). In the data, 162 of 1,080 values
#' (15 percent) are missing; weeks 1 to 4 are complete, 26 of the 90
#' patients have at least one missing value (17 from week 5, 8 from week 6, 1
#' from week 7), and about 19 to 26 percent of the values are missing in each
#' of weeks 5 to 12. Ignoring the missing values (complete cases) tends to
#' over-estimate the average trajectory, because low-efficacy patients have
#' flatter slopes and are lost first.
#'
#' @format A tibble in long format with 1,080 rows (90 patients x 12 weeks)
#'   and 4 variables:
#' \describe{
#'   \item{id}{Patient identifier, integer, 1 to 90.}
#'   \item{week}{Week of rehabilitation, integer, 1 to 12.}
#'   \item{efficacy}{Baseline cardiac self-efficacy (constant within a
#'     patient), numeric, nominally 0 to 100 (observed 10 to 90); higher means
#'     more confidence.}
#'   \item{active_minutes}{Average daily physical activity in minutes, at
#'     least 0 (observed 0 to 142). Higher is better. Contains `NA` for the
#'     162 missing observations.}
#' }
#'
#' @source Simulated, see `data-raw/datasets.R`.
#'
#' @examples
#' head(cardiac_rehab)
"cardiac_rehab"


#' Longitudinal Data from an Inpatient Depression Trial (Claus et al., 2020)
#'
#' @description
#' Real data (not simulated) of a pragmatic parallel-group randomized
#' controlled trial in a routine inpatient setting for unipolar depressive
#' disorders: 43 patients, treatment as usual (TAU) versus placebo
#' amplification (PA), measured four times during treatment. For the BDI-II
#' and the HAMD, lower is better. This is a re-export of `claus_2020` from the
#' \pkg{clinicalsignificance} package. Used in Chapter 13 of the book.
#'
#' @details
#' The trial implemented an intervention that sought to amplify the placebo
#' response of antidepressants (Claus et al., 2020). `treatment` is `"TAU"`
#' (treatment as usual) or `"PA"` (placebo amplification), as in the
#' documentation of \pkg{clinicalsignificance}.
#'
#' **Sample.** 43 patients: 20 in TAU and 23 in PA, each with 4 waves (172
#' rows, `time` 1 to 4). Every patient has a BDI-II at wave 1.
#'
#' **Missing data.** BDI-II: 9 of 172 values are missing, all from 3 patients
#' who were observed only at wave 1 (`id` 4 and 17 in PA, `id` 27 in TAU) and
#' miss waves 2 to 4; the other 40 patients are complete (so a pre-post
#' analysis of waves 1 and 4 drops 3 of 43 patients). The secondary outcomes
#' have 8 to 10 missing values each, mostly from the same 3 patients.
#' Missing values are not imputed.
#'
#' **Scales.** The BDI-II ranges from 0 to 63 (observed 2 to 53); the mean
#' BDI-II is 37.2 in TAU and 33.4 in PA at wave 1. Directions follow the
#' \pkg{clinicalsignificance} documentation: lower is better for `bdi` and
#' `hamd`, higher is better for `shaps` and `who`.
#'
#' @format A tibble with 172 rows (43 patients x 4 waves) and 9 variables:
#' \describe{
#'   \item{id}{Patient identifier, numeric, 1 to 43.}
#'   \item{age}{Age in years, numeric (19 to 61).}
#'   \item{sex}{Factor with levels `"Female"` and `"Male"`.}
#'   \item{treatment}{Factor with levels `"TAU"` (treatment as usual, n = 20)
#'     and `"PA"` (placebo amplification, n = 23).}
#'   \item{time}{Measurement occasion, numeric, 1 to 4, in the order of the
#'     four examinations during treatment.}
#'   \item{bdi}{Beck Depression Inventory II score, 0 to 63. Lower is better.}
#'   \item{shaps}{Snaith-Hamilton Pleasure Scale score (observed 0 to 14).
#'     Higher is better.}
#'   \item{who}{WHO-Five Well-Being Index score (observed 0 to 18). Higher is
#'     better.}
#'   \item{hamd}{Hamilton Rating Scale for Depression score (observed 2 to
#'     32). Lower is better.}
#' }
#'
#' @source
#' Data from the OSF project \url{https://osf.io/rc754/}, via
#' \code{\link[clinicalsignificance]{claus_2020}} in the \pkg{clinicalsignificance}
#' package.
#'
#' @references
#' Claus, B. B., Scherbaum, N., & Bonnet, U. (2020). Effectiveness of an
#' Adjunctive Psychotherapeutic Intervention Developed for Enhancing the
#' Placebo Effect of Antidepressants Used within an Inpatient-Treatment
#' Program of Major Depression: A Pragmatic Parallel-Group, Randomized
#' Controlled Trial. \emph{Psychotherapy and Psychosomatics}, 89(4), 258-260.
#' \doi{10.1159/000505855}
#'
#' @seealso
#' \code{\link[clinicalsignificance]{claus_2020}}
#'
#' @examples
#' head(placebo)
"placebo"
