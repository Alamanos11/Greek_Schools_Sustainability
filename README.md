# Education for sustainability in Greek primary schools: national teacher survey (N = 391)

Data and analysis code for the article *Widely held values, costly practices: beliefs, reported
practice and perceived barriers in education for sustainability among Greek primary teachers*
(Sustainability). The survey asked teachers in Greek public primary schools about their beliefs
concerning education for sustainability (ESD), the classroom practices they report, the barriers
they perceive and their appraisal of their own implementation.

- Sample: 391 teachers, recruited through a nationally circulated link (non-probability sample)
- Fieldwork: 22 May – 30 September 2026
- Instrument: 45 five-point items in the archived questionnaire, plus background questions
  (the data file holds one further barrier item, `BAR_10`; see *Known features* below)
- Language of administration: Greek

Every figure, table and statistic in the article and its Supplementary Information is produced
by the scripts below from the two data files.

## Contents

| File | What it is |
|---|---|
| `national_N391_teaching_dataset.csv` | Responses, one row per teacher |
| `item_cost_coding.csv` | Institutional-cost codes of the practice items, three coders |
| `national_edu_analysis.R` | Main analysis: scores, reliability, factor analyses, 54 background comparisons, Models 1–3 |
| `robustness_checks.R` | Bootstrap, MM-estimator, adjustment for background, careless-responding screen, latent-variable model |
| `revision_analyses.R` | Analyses added in the first revision (crossed random-effects models, ω and HTMT, equivalence curve, blocks, method factor, reverse path model) |
| `revision_R3_analyses.R` | Analyses added in the second revision (explanatory item-response models, thresholds, wording factor, Eurostat comparison and weights, timing, staffing proxies) |
| `revision_R4_analyses.R` | Analyses added in the third revision (cross-level interaction intervals and equivalence, nine- vs ten-item barriers score, critical-stance item correlations, barriers by period, degrees of freedom) |
| `paper_figures_R4.R` | Figures 1–4 of the article |
| `paper_figures.R` | Tables and the figures of the first submission |

## Reproducing the analysis

R 4.3.3 with lavaan 0.6-17, lme4 1.1-35.1, lmerTest 3.1-3, ordinal 2023.12-4, psych 2.4.1,
GPArotation 2024.2-1, sandwich 3.1-0, lmtest 0.9-40, robustbase 0.99-2, boot 1.3-30,
effectsize 0.8.6, sjPlot 2.8.15, tidyverse 2.0.0 and ggplot2 3.4.4 (the versions of the
archived run). Other versions give the same estimates; bootstrap intervals can differ in the
third decimal.

Put the two data files in the working directory (or set the environment variable
`ESD_PROJECT_DIR` to their folder) and run each script with `Rscript`, for example
`Rscript revision_R4_analyses.R`. The scripts are independent: each reads the data and builds
the construct scores itself. Each sets `set.seed(2026)`, so bootstrap intervals, parallel
analyses and figure jitter reproduce exactly. Outputs are written to subfolders of the
working directory.

## Measures

Construct scores are the mean of their items; there are no missing values on any rated item.

| Construct | Items | α |
|---|---|---|
| Idealistic beliefs | 4 | .72 |
| Critical stance toward ESD | 5 | .78 |
| ESD practices | 9 | .84 |
| Equality and democratic practices | 9 | .79 |
| Perceived barriers | 9 (`BAR_1`–`BAR_9`) | .84 |
| Self-rated implementation | 6 | .78 |

Nine items were negatively worded by design and are reverse-scored. `BEL_6` is reverse-scored
in addition, on the factor-analytic grounds given in `national_edu_analysis.R` (Step 5b).

### Institutional-cost coding

Each practice item carries a code on a three-level rubric specified before the response
frequencies were examined: (1) no resource beyond classroom talk; (2) teacher planning time;
(3) institutional resource (materials, budget, timetable change or an actor outside the
classroom). Three coders worked independently and blind to the response distributions; the
analysis uses the modal level. The codes describe what each activity is judged to require; they
are not measurements of cost. Belief items are coded for completeness but enter only as a
reference band in Figure 1.

## Known features of the instrument

- `BAR_10` is present in the data but absent from the archived questionnaire, which was copied
  from the web form while the form was active; the form has since been closed and the item's
  wording cannot be recovered. From the third revision on it enters no score or figure.
  `revision_R4_analyses.R` (U2) reports every analysis with and without it.
- On the web form the self-appraisal block appeared under the instruction of the barriers scale;
  the two-item enabling-conditions subscale (`APP_7`, `APP_8`) is therefore reported
  descriptively and excluded from inferential analysis.
- The awareness item on the Reference Framework of Competences for Democratic Culture had three
  options on the form but is stored in binary form.
- Teaching post was an open field and is collapsed into three groups for analysis.

## Participants and consent

Participation was voluntary and anonymous and was preceded by an information page and a consent
question; all 391 retained cases consented. No names, contact details, school identifiers, IP
addresses or open-text responses were collected. The data file includes the submission date and
time of each response, which the timing analysis uses.

## Licence and citation

See `LICENSE`. Please cite the article and the archived version of this repository
(Zenodo, https://doi.org/10.5281/zenodo.DOI: 10.5281/zenodo.24681448).
