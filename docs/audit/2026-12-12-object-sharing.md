# Sharing R objects in Framework 2.1.11

December 12, 2026 · [All 163 inputs](2026-12-12-object-sharing.csv) · [Reproduction script](../../scripts/audit-sharing.R) · [Publishing guide](../site/guides/publishing.md) · [Release checks](2026-12-12-cran.md)

Both folder publishing and Cloud preparation exported **145 of 163 inputs**.
The other 18 stopped locally. All 106 structured documents passed the
Framework Cloud representation parser on this machine. No data was uploaded.

The initial audit found 63 ordinary exports, seven exports that lost
context, three unexpected exports of individual values, and 90 rejections.
That inventory drove this implementation. The examples deliberately
include unusual classes and several variations on a single class. These
counts describe only this test set and do not represent the share of R users
covered.

## Published mixed-model payload size

The script fit `lmer(y ~ x + (1 | person))` twice. At 2,500 rows and
250 subjects, the model occupied 333,000 bytes in R and produced a 2,207-byte
JSON file. At 50,000 rows and 5,000 subjects, the model occupied 6,526,312
bytes and produced a 2,211-byte file. These are local measurements for one
formula. More coefficients and predictor levels can increase payload size.

For each fit, the prepared Cloud JSON matched the local model file byte
for byte. The script inspected every bundle file for distinctive subject
IDs, row names, and a private model attribute. None was present. It also
checked the slope against the fitted coefficient and the group count
against the simulated cohort.

## Export boundaries

The client selects the fields before creating any delivery bundle.
A fitted model becomes coefficients, statistics, or other named result
tables. The model object, environments, training frame, fitted values,
residuals, individual random effects, and posterior samples stay local.
There is no catch-all object serialization or Cloud-side model evaluation.

* **Models** retain the terms, category labels, and statistics in their
  supported results. Grouping terms describe group counts and variance
  components. Tests check that the grouping variable label survives and
  that individual random effects and training rows stay in R.
* **Curves** retain the fitted time points, estimates, and strata. The
  tests cover a one-person stratum, censor-only times, tied events, and
  both sides of cumulative-incidence jumps.
* **Explicit data** includes standalone survival records, posterior draws
  data frames, and chain matrices. A requested slice selects rows while
  the column profile continues to summarize the whole input.
* **Figures** contain the plotted marks, labels, and points. Four SVG cases
  also generated a live chart description. Widgets can embed data.

The researcher chooses which results and records to share. These adapters
do not anonymize data. Tests compare explicit table labels, finite numeric
values, and the serialized source object before and after publishing.

## Tested object families

| Family | Exported / tried | Outputs |
| --- | ---: | --- |
| Regression | 20 / 20 | Standard model documents plus specialized tables for ordinal, robust, quantile, multivariate, nonlinear, LOESS, GLS, beta, and zero-inflated fits. |
| Grouped and related models | 14 / 14 | Mixed models including lmerTest, nlme, glmmTMB, GEE, survey and panel fits, single and multiple fixest models, meta-analysis, SEM, matching, and weighting. |
| Survival | 8 / 8 | Cox and parametric fits, stratified survival curves, log-rank and proportional hazards tests, competing risks, survival responses, and a figure including the risk table. |
| Inference | 23 / 23 | Linear and GLM summaries, marginal means and contrasts, pooled imputation, bootstrap standard errors, MANOVA, repeated measures, Tukey tests, tidied results, a Stan GLM, posterior draws, MCMC chains, and other hypothesis tests. |
| Prediction and exploration | 20 / 22 | Tree, forest, XGBoost, SVM, glmnet, discriminant and neural network summaries, supported parsnip and workflow engines, confusion matrices, AUC, PCA, factor analysis, correlations, and clustering. |
| Time series | 11 / 11 | Indexed ts, xts, and zoo values, matrices, ARIMA, Holt-Winters, VAR, STL component variation, autocorrelation, and future forecasts with intervals. |
| Figures and spatial inputs | 30 / 36 | Static ggplot, base, lattice, grid, GGally, heatmap, forest, and other figures, widgets, Vega-Lite JSON, and DAG output. |
| Tables and other objects | 19 / 29 | Data and contingency tables, matrices, display tables, named model comparisons, tinytable, modelsummary, huxtable, HTML kable, kableExtra, table1, gt, gtsummary, and flextable. |

The 145 outputs consisted of 106 structured JSON documents, 24 SVGs,
14 HTML files, and one Vega-Lite specification. A result table represents
selected statistics. For example, ROC output reports AUC, scale, and counts,
K-means reports cluster sizes and within-cluster sums of squares, and
matching reports overall weight counts and effective sample size. These
summaries do not reproduce an entire model report or a runnable model.

## Result sharing across clients

The 163-input inventory is specific to R. The Python and Stata passes used
their own native objects, commands, and tests. This crosswalk describes
the output choices so a team using several languages can select comparable
results. The clients can use different estimators, scales, and intervals.

| Analysis | R | Python | Stata |
| --- | --- | --- | --- |
| Survival curves and tests | Fitted survival or cumulative incidence steps, Cox and parametric fits, and tests | Fitted event tables and custom timelines, competing risks, Cox and accelerated failure time fits, and log-rank tests | Original Kaplan–Meier times or selected reporting times for unweighted, single-record data, survival regression, and tests |
| Model comparisons | Named lists of fits and multiple fixest results, marginal means, and contrasts | Named model dictionaries, contrasts, Wald tests, and average marginal effects | Fit statistics from stored estimates, marginal effects, linear combinations, and tests |
| Repeated observations | Mixed models, GAM random effects, GEE, and survey fits | MixedLM, Bayesian mixed GLMs, and GEE | Mixed, selected multilevel GLMs, and GEE |
| Prediction metrics | ROC AUC, confusion counts, and summaries of several estimators | Confusion tables, full ROC and precision-recall curves, pipelines, and search summaries | ROC, classification metrics, MAE, and RMSE from paired values |
| Component analysis | PCA variance and loadings | PCA and related variance and component directions | PCA eigenvalues and variance shares |
| Multiple plots | Patchwork, grid layouts, and composed static figures | Parent figures, mosaics, subfigures, seaborn, and plotnine | Explicitly selected in-memory graphs, optionally combined |
| Time series | ARIMA, VAR, smoothing, autocorrelation, and forecast intervals | ARIMA, SARIMAX, and AutoReg summaries | ARIMA, VAR, and portmanteau tests |

The R and Python clients build the result while preparing publication.
Stata's `fw_result` also works without a project. It can write model JSON,
a numeric CSV, or a graph for local inspection before publishing the file.
Stata keeps model names, effect names, stratum codes, and labels. Use
`times()` to select reporting times. Stata 14.2 batch-mode graph tests
succeeded with SVG and PDF. PNG export failed in that environment.
Run the Stata export immediately after the analysis while the intended
returned results remain available.

The Python revision passed 171 focused tests. Its local Cloud parser check
accepted 70 generated documents, including original curve points and labels.
The Stata 14.2 focused suite passed 30 cases in the checkout and again in
an isolated install. Two Bayesian tests require newer Stata. A separate
run retaining the model files from the results tests produced 22 JSON
documents. The same Cloud parser check used for R accepted all 22, with
matching rows, column counts, and metric counts. These checks exercise local
file preparation and parsing. They do not test production delivery.

## Unsupported inputs in R

| Input | Recommended action |
| --- | --- |
| Preprocessing recipes, distance matrices | Publish selected preprocessing metadata or aggregate distance summaries. A distance matrix can identify individual observations. |
| Animations, igraph, sf, raster, HTML tags, and Shiny apps | Render a suitable file first, use ggraph or an HTML widget, or deploy a running application separately. Select the geographic precision deliberately. |
| Named vectors, factors, scalars, sparse matrices, three-dimensional arrays, list columns, and Arrow tables | Choose a plain table with explicit keys, dimensions, and values. Review memory use and the number of records before expanding sparse or nested data. |
| Arbitrary named lists, functions, and formulas | Select explicit values or publish reviewed source code. Only named lists of supported fits and supported plot collections have automatic collection handling. |

## Corrections verified

* The lmerTest sleepstudy slope now reports the named t statistic (13.01543)
  in place of the denominator degrees of freedom (161). An actual fitted
  model and a synthetic reordered coefficient matrix exercise the extraction.
* The coefficient-test matrix retains its columns in JSON and CSV. Robust
  fits use their own inference. glmmTMB components are separate, and GEE
  output names its working correlation.
* Unnamed expected counts from a chi-squared test acquired valid column
  names. The first local Cloud parser run caught this error.
* A formatted table no longer enters the path error message. The
  show_table test verifies the displayed precision and omission of hidden
  row names. An animation stops before the renderer can write frames.
* A direct xts export preserves dates. The tests verify forecast horizon,
  survival estimates, AUC, model coefficients, and selected other fields
  against the underlying packages. The folder test inspects companion
  files as well as JSON for unintended model data.

## Reproduction and limits

Install the release archive and put the installation first on `R_LIBS`.
The exercise requires more optional analysis packages than the CRAN suite.
Their constructors are listed in the script. Run with Pandoc and svglite.
Set `FW_AUDIT_ARTIFACTS` to an empty local directory to keep a copy of
the prepared payloads for parser checks.

```sh
export FW_AUDIT_ARTIFACTS="$(mktemp -d)"
Rscript --vanilla scripts/audit-sharing.R results.csv
php scripts/check-sharing-contract.php /path/to/framework-cloud "$FW_AUDIT_ARTIFACTS"
```

The run used R 4.6.1 on arm64 macOS, package and synthetic data, and a
temporary project. It exercised real folder delivery and replaced the final
Cloud transport with a test double. It checked the bundle manifest, index,
payload, schema, agreement of output types, and the expected refusal list.
Additional conversions ran separately. The [optional local PHP check](../../scripts/check-sharing-contract.php) called
`ArtifactRepresentation::parse()` on the 106 captured structured documents.
No live Cloud upload, hosted reader review, or native Windows check was
performed for these new formats. Success applies to the tested examples.
Additional distributions, interactions, transformations, and package versions
can require more adapters.
