# The Life Expectancy Monitor (lemur) in context

**Date:** 2026-12-20  


 

---

## 1. The niche in one paragraph

`lemur` is a deterministic life-table scenario calculator. For a population,
sex and calendar year it answers a narrow, transparent question: *if
mortality from one or more causes changed by a chosen percentage over a
chosen age range, what would life expectancy be, and which ages and causes
would drive the change?* It applies the change directly to the
cause-of-death distribution, recomputes the life table, reports the change
in life expectancy at selected ages, and decomposes the change at birth by
age and cause of death with the Andreev et al. (2002) stepwise-replacement
method [1,2]. The Shiny application wraps this in five modes: within a
region, between two regions, male vs female, and two Sustainable Development
Goal (SDG) target modes. The R package exposes the same calculations, and
the GBD 2023 data are bundled so the app and examples run without a database
or network connection [3].

The tools most often named as alternatives answer different questions.
LiST asks what happens when maternal, newborn and child health (MNCH&N)
intervention coverage is scaled up [4,5]; DYNAMO-HIA asks how changes in
risk-factor exposure propagate through chronic disease incidence and
mortality over time [6,7]; IHME's GBD tools provide estimates, uncertainty
intervals, forecasts and downloads rather than a user-defined cause-reduction
scenario [8-10]; PROLONGER is the closest methodological relative, applying
fixed single-cause mortality reductions to uploaded local data to estimate
life-expectancy gains [11]. None of these combines all-age, cause- and
age-specific mortality scenarios, immediate life-table recomputation,
stepwise age/cause decomposition and a bundled multi-country GBD database in
one open R package and web application.

---

## 2. What lemur does

**Inputs.** Region (or two regions in the comparison mode), sex, year,
optional comparison population/sex/year, an age range (0-95), one or more
causes from 18 GBD cause groups (or 21 SDG groups in the SDG modes), and a
percentage change in cause-specific risk of dying (increase or decrease,
-100 to +100%). The SDG modes package the same machinery with sliders mapped
to SDG target wording [3].

**Calculation.** The selected percentage change is applied to the
cause-specific mortality schedule. Cause-specific survival probabilities are
recombined into all-cause `qx`, and a new abridged life table is built with
the same age intervals and `ax` as the input table. No population projection,
risk-factor model or external data are needed. The method is the associated
single-decrement life-table approach: mortality from causes outside the
scenario is held at its observed level, and causes are treated as
independent competing risks [12,3].

**Outputs.** Life-expectancy change at selected ages; cause-of-death
distribution before and after the scenario; the life table before and after;
the decomposition of the change in life expectancy at birth by age, by cause,
or both; an interactive world map; and comparison tables. In the two
comparison modes the gap in life expectancy between regions or sexes is
decomposed by age and cause [3].

**Data and reach.** The package bundles GBD 2023 estimates: 216 locations
(countries, territories and aggregates), 1990-2023, 18 causes (21 in the SDG
grouping), 22 abridged age groups and three sex categories [3]. The Shiny
app runs in local mode from the bundled data or in server mode backed by
PostgreSQL; the same code is packaged for Docker. The R functions accept
user-supplied life-table and cause-of-death tables with the documented
columns, so the method is not restricted to the bundled data.

**What it is not.** `lemur` is not an intervention-effectiveness model, not a
risk-factor or disease microsimulation, not a forecasting model, and not a
data portal. It works with point estimates; GBD uncertainty intervals are
not propagated. It evaluates a current-period counterfactual, not a future
trajectory.

---

## 3. Alternatives at a glance

### Table 1. Core question and user controls

| Tool                           | Primary question                                                          | What the user varies                                                                                                             | Main output                                                                                                                             |
| ------------------------------ | ------------------------------------------------------------------------- | -------------------------------------------------------------------------------------------------------------------------------- | --------------------------------------------------------------------------------------------------------------------------------------- |
| **lemur**                      | What if cause-specific mortality changed by x% at selected ages?          | Region, sex, year, age range, causes, % change; optional second population or SDG target                                         | Life expectancy change, modified life table, COD profile, age/cause decomposition of Δe0, comparisons                                   |
| **LiST**                       | What if coverage of MNCH&N interventions scaled up?                       | Coverage trajectories of maternal, newborn, child health and nutrition interventions; effectiveness; baseline data               | Lives saved and deaths averted by cause and intervention; neonatal, infant, under-5 and maternal mortality rates; stillbirths           |
| **DYNAMO-HIA**                 | What if a policy changes risk-factor exposure?                            | One risk factor per scenario (e.g. smoking, alcohol, BMI) plus user-supplied prevalence, incidence, relative risks and mortality | Life expectancy, disease-free life expectancy, disease prevalence, mortality/survival by age, sex, risk state and time                  |
| **IHME GBD Results / Compare** | What are the GBD estimates for this cause, risk, place, year, age or sex? | Indicator, cause/risk, location, year, age, sex (query only; no counterfactual)                                                  | Estimates with 95% uncertainty intervals, life tables, life expectancy, HALE, deaths, DALYs, risk attribution; charts and CSV downloads |
| **IHME GBD Foresight**         | What do GBD forecasts and alternative future scenarios look like?         | Forecast scenario, country, outcome; pre-computed reference and alternative risk-factor scenarios                                | Forecasts for 2022-2050 of deaths, life expectancy, YLLs, YLDs, DALYs and risk exposure (SEV)                                           |
| **PROLONGER (LISSO)**          | What if a local area reduced one cause of death by 5-20%?                 | Uploaded local mortality and population data; one cause; fixed 5/10/15/20% reduction; optional sex/race stratification           | Lives saved, life-expectancy gain, tables, bar charts and maps for local priority setting                                               |

### Table 2. Data, time logic and access

| Tool                           | Data and geography                                                                                                               | Time logic                                                                | Interface and access                                                              |
| ------------------------------ | -------------------------------------------------------------------------------------------------------------------------------- | ------------------------------------------------------------------------- | --------------------------------------------------------------------------------- |
| **lemur**                      | Bundled GBD 2023: 216 locations, 1990-2023, 18 causes (21 SDG), 22 ages, 3 sexes                                                 | Current-period counterfactual (comparative statics); not a forecast       | R package + Shiny app (hosted or local/offline) + Docker; GPL-3; source on GitHub |
| **LiST**                       | Default LMIC data from DHS/MICS and UN/WHO sources, editable; country, region or district; not intended for high-income settings | Forward projection from baseline to target year under a coverage scale-up | Spectrum desktop package (Windows) or LiST Online web app; free                   |
| **DYNAMO-HIA**                 | User-supplied epidemiological data; default EU datasets for three risk factors and ten health outcomes; extensible               | Dynamic one-year-step projection over time, reference vs intervention     | Desktop application (Java); version 2.0.8 (2018); free download                   |
| **IHME GBD Results / Compare** | GBD 2023: 204 countries and territories (plus subnational estimates, 660 locations), 1990-2023                                   | Historical estimates                                                      | Web tools; account required; free for non-commercial use                          |
| **IHME GBD Foresight**         | GBD 2021 forecasts for 204 countries and territories                                                                             | Forecasts 2022-2050 for reference and alternative scenarios               | Web visualization                                                                 |
| **PROLONGER (LISSO)**          | User-uploaded local mortality/population data; Baltimore City case study                                                         | Current-period counterfactual for a local population                      | R Shiny web tool; described in a peer-reviewed paper                              |

**Table 3. Analytic capabilities**

Legend: ⬤ = core or built-in feature; ◐ = partial or limited; ○ = not a
feature.

| Capability                                        | lemur | LiST | DYNAMO-HIA | GBD Results / Compare | GBD Foresight | PROLONGER |
| ------------------------------------------------- |:-----:|:----:|:----------:|:---------------------:|:-------------:|:---------:|
| User-defined % change in selected causes          | ⬤     | ○    | ○          | ○                     | ○             | ◐         |
| User-selected age range for the scenario          | ⬤     | ○    | ○          | ○                     | ○             | ○         |
| Multiple causes with separate or common changes   | ⬤     | ◐    | ◐          | ○                     | ○             | ○         |
| Intervention coverage and effectiveness           | ○     | ⬤    | ○          | ○                     | ○             | ○         |
| Risk-factor exposure to disease pathway           | ○     | ◐    | ⬤          | ○                     | ◐             | ○         |
| All-age life table / life expectancy              | ⬤     | ○    | ⬤          | ⬤                     | ⬤             | ⬤         |
| Stepwise age/cause decomposition of Δe0 (Andreev) | ⬤     | ○    | ○          | ○                     | ○             | ○         |
| Built-in multi-location database                  | ⬤     | ◐    | ◐          | ⬤                     | ⬤             | ○         |
| Cross-region, sex and time comparison             | ⬤     | ◐    | ◐          | ⬤                     | ⬤             | ◐         |

Notes: marks reflect documented primary features as of December 2026.
PROLONGER applies one cause at a time and fixed 5/10/15/20% reductions [11].
DYNAMO-HIA models one risk factor per scenario but can include multiple
diseases and can be extended with other risk factors and outcomes [6,7]. LiST
models packages of interventions that can affect several causes at once and
includes nutrition-related risk factors as intermediate outcomes of coverage
[4,5]. GBD Foresight's alternative scenarios are generated in IHME's
forecasting framework from risk-factor exposure trajectories, not by directly
reducing cause-specific mortality in a current-period life table [9,10]. GBD
Results / Compare reports observational estimates and uncertainty intervals;
it does not accept a user-defined counterfactual [8].

---

## 4. Head-to-head with the named alternatives

### 4.1 Lives Saved Tool (LiST)

LiST is a mathematical model, hosted in the Spectrum platform, that estimates
the mortality impact of scaling up maternal, newborn, child health and
nutrition interventions in low- and middle-income countries. Its inputs are
intervention coverage trajectories, effectiveness estimates, affected
fractions and baseline mortality; its outputs are lives saved and deaths
averted by cause and intervention, mortality rates (neonatal, infant,
under-five, maternal) and stillbirths. A demographic projection module
provides the population denominators. It explicitly excludes chronic
diseases, neglected tropical diseases, injuries and adolescent health, and
is not appropriate for high-income settings [4,5,13].

**Difference from lemur.** The lever in LiST is intervention coverage; the
lever in `lemur` is a cause-specific mortality change. LiST is restricted to
the MNCH&N age and cause space; `lemur` covers all ages, all 18 GBD cause
groups and arbitrary percentage changes. LiST reports lives saved and
cause-specific mortality rates in a forward projection; `lemur` reports a
life table, life-expectancy change and its age/cause decomposition for the
selected calendar year. LiST is the right tool when the question is "which
interventions and coverage gains would avert deaths?"; `lemur` is the right
tool when the question is "what would a given mortality reduction imply for
life expectancy, and where does it come from?" The two are complementary:
LiST estimates the mortality reduction achievable through coverage, and
`lemur` translates a mortality reduction (including an SDG target) into its
demographic life-expectancy consequence.

### 4.2 DYNAMO-HIA

DYNAMO-HIA is a dynamic health impact assessment model for quantifying how
policy-induced changes in health determinants affect population health. It
uses a partial micro-simulation based on a Markov multi-state model: risk
factor histories are simulated, then disease life tables translate them into
disease incidence, prevalence and mortality over time. Default datasets cover
smoking, alcohol and body mass index and ten health outcomes (nine chronic
diseases and all-cause mortality) in the European Union, and the model can be
extended. Outputs include life expectancy,
disease-free life expectancy, prevalence and mortality/survival by age, sex
and risk-factor state [6,7].

**Difference from lemur.** DYNAMO-HIA models a causal pathway (policy or
risk-factor distribution -> disease incidence/mortality -> health outcomes)
and requires user-supplied epidemiological data on prevalence, incidence,
relative risks and mortality. It is dynamic and focused on chronic disease
and risk-factor mediation, with one risk factor per scenario. `lemur` does
not model risk factors or disease incidence: it takes the cause-of-death
distribution as given and applies a direct cause-specific reduction. It is
therefore much lighter to run and can use the bundled 216-location GBD
database immediately. DYNAMO-HIA answers a policy mechanism question over
time; `lemur` answers an immediate demographic accounting question with
decomposition. They sit at different points of the causal chain and are
complements rather than substitutes.

### 4.3 IHME GBD tools

IHME's GBD ecosystem is the source of the estimates `lemur` uses, but it is
not a single tool and the interactive components are not cause-reduction
scenario calculators.

- **GBD Results and GBD Compare** let users query, visualise and download
  GBD 2023 estimates (204 countries and territories, 1990-2023; measures such
  as life tables, life expectancy, HALE, deaths, YLLs, YLDs, DALYs, risk
  attribution, and 95% uncertainty intervals). They describe the estimated
  burden; they do not accept a user-defined "reduce cause x by y%" scenario
  [8].
- **GBD Foresight** exposes GBD 2021 forecasts (2022-2050) for deaths, life
  expectancy, YLLs, YLDs, DALYs and risk exposure (SEV), including reference
  and alternative future scenarios. Those scenarios are produced by IHME's
  forecasting framework, with risk-factor exposure trajectories and forecast
  models; the platform is not a front end for arbitrary cause-specific
  mortality reductions at a chosen age range [9,10].
- GBD publications also include pre-specified scenario analyses (for example,
  risk-elimination scenarios in the GBD 2021 forecasting work) with
  uncertainty intervals [10].

**Difference from lemur.** `lemur` uses the same underlying GBD 2023
estimates, but adds a transparent user-controlled counterfactual, a
recalculated life table, age/cause decomposition, and comparison modes across
regions, sexes and time. It is an independent open-source R package and Shiny
app, not an IHME product. Conversely, GBD tools provide what `lemur` does not:
uncertainty intervals, a much larger cause hierarchy, risk attribution,
non-fatal burden and long-range forecasts. Users who need the GBD estimate
itself, its uncertainty, or a forecast should use the IHME tools; users who
need to ask "what if cause-specific mortality were reduced?" should use
`lemur`.

### 4.4 PROLONGER (LISSO): the closest methodological relative

PROLONGER is a web-based R Shiny tool developed with the Baltimore City
Health Department. Users upload local mortality data (individual-level or
aggregated) and population estimates; the tool computes observed life
expectancy, applies a 5%, 10%, 15% or 20% reduction to one cause of
preventable death, and estimates lives saved and life-expectancy gains. Lives
saved are simulated with the LISSO agent-based model, and the tool returns
tables, bar charts and maps for neighbourhood-level priority setting [11].

**Difference from lemur.** This is the closest tool in question: both turn a
cause-specific mortality reduction into a life-expectancy gain. The
differences are scope and engine. PROLONGER is designed for local areas and
user-uploaded data, applies fixed reductions to one cause at a time, and uses
a stochastic simulation for lives saved. `lemur` ships a global multi-country
database (GBD 2023), accepts arbitrary percentages, multiple causes and a
chosen age range, uses a deterministic associated single-decrement life-table
calculation, decomposes the change by age and cause, and supports comparison
modes across regions, sexes and time. The two tools answer the same family of
questions at different scales and with different degrees of scenario
flexibility; PROLONGER is a useful citation for the local-health-department
use case, while `lemur` generalises the demographic calculation and adds
multi-country comparative analysis.

### 4.5 Adjacent data portals

The Human Mortality Database (HMD), UN World Population Prospects (WPP) and
WHO Global Health Observatory (GHO) provide observed mortality, population
and life-table estimates but no scenario engine. They are data sources and
benchmarks rather than alternatives. `lemur`'s GBD-derived life tables have
been compared with HMD for e0 and e65 as an external check (see
`docs/study_hmd_validation.md`).

---

## 5. Visual comparison

### Figure 1. Positioning map

![Positioning of lemur among related mortality and health-impact tools](figures/software_positioning.svg)

*Figure 1. Qualitative positioning by documented scope and output. The
horizontal axis runs from intervention coverage or risk-factor changes
(left) to direct cause- or age-specific mortality changes (right). The
vertical axis runs from deaths, burden and forecasts (bottom) to life
expectancy with age/cause decomposition (top). Placement reflects each
tool's primary design and is not a quality ranking; distances are
illustrative.*

### Figure 2. What each tool models

![Workflow comparison of lemur and related tools](figures/software_workflows.png)

*Figure 2. The five workflows differ in both the user's lever and the
modelled mechanism, not merely in software packaging. The `lemur` workflow
is highlighted in blue.*

### Which tool for which question?

| Question                                                                                                      | Best-fit tool             |
| ------------------------------------------------------------------------------------------------------------- | ------------------------- |
| What if cause-specific mortality fell or rose by x% at selected ages? What are the age/cause contributions?   | **lemur**                 |
| What if coverage of MNCH&N interventions scaled up? How many lives would be saved?                            | **LiST**                  |
| What if a policy changed risk-factor exposure? What happens to chronic disease and life expectancy over time? | **DYNAMO-HIA**            |
| What are the GBD 2023 estimates, their uncertainty, or downloadable data?                                     | **GBD Results / Compare** |
| What do GBD forecasts and alternative future scenarios to 2050 look like?                                     | **GBD Foresight**         |
| What would a local neighbourhood gain from reducing one cause of death by 5-20%?                              | **PROLONGER**             |

---

## 6. Boundaries and limitations of lemur

- **Assumption of independent competing risks.** The scenario modifies the
  cause-specific mortality schedule and recomputes the life table with other
  causes unchanged. It is an associated single-decrement calculation, not a
  causal model of interventions or risk factors [12,2].
- **Point estimates only.** GBD uncertainty intervals are not bundled, and
  scenario uncertainty is not propagated. Results should be read as
  deterministic comparative statics.
- **No forecasting.** Results describe what life expectancy would be in the
  selected calendar year under a counterfactual cause-of-death distribution;
  they are not projections to a future year.
- **No intervention or risk-factor translation.** The user specifies a
  mortality change directly. If the question is which interventions achieve
  that change, or how a risk-factor policy propagates through disease
  incidence, LiST or DYNAMO-HIA is the appropriate tool.
- **Data scope.** The hosted app is built on bundled GBD 2023 estimates (with
  the round-consistency caveats documented in
  `docs/study_gbd_round_consistency.md`); user-supplied data can be analysed
  through the R functions.



---

## References

1. Andreev EM, Shkolnikov VM, Begun AZ. Algorithm for decomposition of
   differences between aggregate demographic measures and its application to
   life expectancies, healthy life expectancies, parity-progression ratios
   and total fertility rates. *Demographic Research* 2002;7:499-522.
   doi:10.4054/DemRes.2002.7.14.
2. Chiang CL. *Introduction to Stochastic Processes in Biostatistics*.
   Wiley, 1968.
3. Pascariu MD, Aburto JM, Canudas-Romo V. *lemur: Life expectancy monitor
   upscaled in R* (version 2.2.3) [computer software]. GitHub:
   <https://github.com/mpascariu/lemur>; web app:
   <https://life-expectancy.org/app/>. Concept DOI:
   <https://doi.org/10.5281/zenodo.24270032>. Accessed 20 December 2026.
4. Walker N, Tam Y, Friberg IK. Overview of the Lives Saved Tool (LiST).
   *BMC Public Health* 2013;13(Suppl 3):S1.
   doi:10.1186/1471-2458-13-S3-S1.
5. Winfrey W, McKinnon R, Stover J. Methods used in the Lives Saved Tool
   (LiST). *BMC Public Health* 2011;11(Suppl 3):S32.
   doi:10.1186/1471-2458-11-S3-S32.
6. Lhachimi SK, Nusselder WJ, Smit HA, van Baal P, Baili P, Bennett K, et
   al. DYNAMO-HIA - a dynamic modeling tool for generic health impact
   assessments. *PLoS ONE* 2012;7(5):e33317.
   doi:10.1371/journal.pone.0033317.
7. DYNAMO-HIA project. DYNAMO-HIA 2.0.8 software and user guide. National
   Institute for Public Health and the Environment (RIVM), 2018.
   <https://www.dynamo-hia.eu/en> (accessed 20 December 2026).
8. Institute for Health Metrics and Evaluation (IHME). GBD Results; GBD
   Compare; GBD 2023 data and tools guide. Seattle, WA: IHME, University of
   Washington.
   <https://www.healthdata.org/research-analysis/about-gbd/gbd-data-and-tools-guide>;
   <https://www.healthdata.org/data-tools-practices/interactive-visuals/gbd-results>;
   <https://www.healthdata.org/data-tools-practices/interactive-visuals/gbd-compare>
   (accessed 20 December 2026).
9. Institute for Health Metrics and Evaluation (IHME). GBD Foresight
   Visualization. Seattle, WA: IHME, University of Washington, 2024.
   <https://www.healthdata.org/data-tools-practices/interactive-visuals/gbd-foresight-visualization>
   (accessed 20 December 2026).
10. GBD 2021 Forecasting Collaborators. Burden of disease scenarios for 204
    countries and territories, 2022-2050: a forecasting analysis for the
    Global Burden of Disease Study 2021. *The Lancet*
    2024;403(10440):2204-2256.
    doi:10.1016/S0140-6736(24)00685-8.
11. Chandran A, Xu C, Gross J, Leifheit KM, Phelan-Emrick D, Helleringer S,
    Althoff KN. A web-based tool for quantification of potential gains in
    life expectancy by preventing cause-specific mortality. *Frontiers in
    Public Health* 2021;9:663825. doi:10.3389/fpubh.2021.663825.
12. Preston SH, Heuveline P, Guillot M. *Demography: Measuring and Modeling
    Population Processes*. Blackwell, 2001.
13. The Lives Saved Tool (LiST). About LiST; LiST Online.
    <https://www.livessavedtool.org/about-1>;
    <https://list.spectrumweb.org/> (accessed 20 December 2026).
