# TAF template for a Gadget3 assessment

This is a template for a stock assessment with
[Gadget3](https://gadget-framework.github.io/gadget3/) using the TAF
(Transparent Assessment Framework). It follows the
[SAM TAF template](https://github.com/ices-tools-dev/sam_taf_template): the
same steps, folder layout and output tables, so the SAG and ASD upload files,
their DATSU checks and the forecast report are written the same way.

The example is a **simulated stock**, so the template holds no real data. The
fit can be checked against the simulated truth (`boot/data/g3_data_truth.csv`).

## Flow

``` mermaid
flowchart TD
  A[("<b>boot/initial/data</b><br/>g3_data (CSV), model.R (model definitions),<br/>maturity, reference points, TAC, stock info")]
  B[("<b>boot/data</b>")]
  C[("<b>data</b><br/>g3_data.rds, model.R, catch, survey index")]
  D[("<b>model</b><br/>iterative reweighting, fit, retrospective,<br/>leave-one-out, jitter, forecast")]
  E[("<b>output</b><br/>result and forecast tables,<br/>FLStock, SAG and ASD upload files")]
  F[("<b>report</b><br/>plots, rounded tables")]
  U("utilities_model_G3.R<br/>(actions, parameters, summaries)")
  P0("taf.boot()")
  P1("data.R")
  P2("model.R")
  P3("output.R")
  P4("report.R")
  A --> P0 --> B --> P1 --> C --> P2 --> D --> P3 --> E --> P4 --> F
  U -.-> P2
  U -.-> P3
  B -.-> P2
  B -.-> P3
  C -.-> P3
  C -.-> P4
  D -.-> P4
  classDef boot fill:#cfd6e0,stroke:#8a96a8,color:#1f2933
  classDef data fill:#bcd4f0,stroke:#6f95c4,color:#1f2933
  classDef model fill:#b6e0d6,stroke:#5fa596,color:#1f2933
  classDef output fill:#c8e6b5,stroke:#7cad62,color:#1f2933
  classDef report fill:#f3d9a6,stroke:#c9a35a,color:#1f2933
  class A,B boot
  class C data
  class D model
  class E output
  class F report
```

Cylinders are data (folder names in bold), rounded boxes are the steps that
read and write them. Dashed arrows: a step also reads an earlier folder or the
model definition. Data only flow forwards.

## Running

``` r
install.packages("TAF")
install.packages("icesTAF")
install.packages("icesAdvice")

library(TAF)
install.packages(deps(installed = FALSE),
                 repos = c("https://gadget-framework.r-universe.dev",
                           "https://ices-tools-prod.r-universe.dev",
                           "https://flr.r-universe.dev",
                           "https://cloud.r-project.org"))
taf.boot()
source.all()
```

gadget3, gadgetutils and gadgetplots are pinned in `boot/SOFTWARE.bib`:
`taf.boot()` installs them from GitHub in `boot/library`, and the scripts
load them from there with `taf.library()`. TMB compiles the model, so a C++
toolchain is needed (Rtools on Windows, the Xcode command line tools on
macOS).

The example runs in a few minutes on 8 cores, most of it in the iterative
reweighting and the retrospective. The parallel runs use `mclapply`, so on
Windows they run one at a time.

## Software

Tested with R 4.6 and:

- gadget3 1.1-0. Elvarsson BÞ et al. gadget3: Globally applicable Area
  Disaggregated General Ecosystem Toolbox.
  <https://gadget-framework.github.io/gadget3/>
- gadgetutils 3667a21 and gadgetplots f4e04ec (GitHub, gadget-framework)
- TAF 4.3.1, icesAdvice 2.1.2, icesSAG 1.6.2, icesASD 0.0.2, icesDatsuQC
  1.2.0, FLCore 2.6.33

gadget3, gadgetutils and gadgetplots are pinned in `boot/SOFTWARE.bib`.

## Details

Each step runs its own scripts, which read data and write the next folder.

### The model: model.R and utilities_model_G3.R

A Gadget3 model is R code, not a configuration file. It is in two parts.

`boot/initial/data/model.R` holds the model definitions. It is a TAF input
like the data: `taf.boot()` copies it to `boot/data`, and `data.R` copies it
to `data/model.R`, checking that every fleet named in the data is one of its
fleets. The scripts that need the model definitions
`source("data/model.R")`; `util_model_build()` then reads them from the script
that calls it.

`utilities_model_G3.R` describes how the stocks and fleets are modelled:

- `g3_settings`: the step of each survey fleet (`survey_steps`), Fbar ages,
  the years of landings that split the projected harvest rate among the
  commercial fleets (`hr_share_years`), and the survey indices with an
  estimated slope (`si_free_slope`).
- `util_model_actions()`: stock, fleet and likelihood actions for the model
  definitions in `data/model.R`. The example is a single stock with half-year
  steps, a commercial fleet with landings data, and a survey fitted to length
  distributions, an age-length key and three length-group indices.
- `g3_model_params()`: starting values, bounds and which parameters are
  estimated.
- `util_model_atage()`, `util_model_summary()`: numbers, weights, maturity,
  catch and F at age, and the yearly recruitment, SSB, total biomass, catch
  and Fbar, from the model's detailed report, summed over the stocks. The
  model is length based, so F at age is `-log(1 - C/N)` from catch and
  numbers at age. SSB uses the maturity ogive by length in
  `boot/data/maturity.csv`, or, in a model with a mature stock (a stock with
  the name part `maturity = "mat"`), the biomass of the mature stock.

A fleet of `model.R` with a step in `g3_settings$survey_steps` is a survey
fleet; every other fleet is commercial, and needs a `<fleet>_landings.csv`.
Each catch distribution is fitted to the catch of its fleet.
Commercial fleets use `g3a_predate_catchability_project()`: landings in data
years, and in projection years a harvest rate by year (`hr.<year>`) times the
fleet's share (`<fleet>.hr_share`, its share of the landings in the last
`g3_settings$hr_share_years` data years). Recruitment in projection years is
a parameter by year (`<species>.rec.proj.<year>`). The forecast sets both.

### data.R

``` mermaid
flowchart TD
  A[("<b>boot/data</b><br/>g3_data: one CSV per data set,<br/>model.R")]
  S("data_G3.R")
  B[("<b>data</b><br/>g3_data.rds, model.R,<br/>catch.csv, survey_index.csv")]
  A --> S --> B
  classDef boot fill:#cfd6e0,stroke:#8a96a8,color:#1f2933
  classDef data fill:#bcd4f0,stroke:#6f95c4,color:#1f2933
  class A boot
  class B data
```

Each CSV in `boot/data/g3_data` is one data set, named after the file
`<source>_<type>.csv`, where the source is a fleet or survey of the model.
These are the names `gadgetutils::g3_iterative_default_grouping()` expects:
the iterative reweighting weights the likelihood components of each source
together.

| File | Columns | Used as |
|---|---|---|
| `<fleet>_landings.csv` | year, step, weight (kg) | landings of the fleet |
| `<fleet>_ldist.csv` | year, step, length, number | length distribution |
| `<fleet>_aldist.csv` | year, step, age, length, number | age-length key |
| `<fleet>_matp.csv`, `<fleet>_sexdist.csv` | year, step, stock, [age,] length, number | distribution by stock: maturity in a model with immature and mature stocks, or sex |
| `<survey>_SI.csv`, `<survey>_len<n>SI.csv` | year, step, [length], number or weight | survey index, the whole stock or one length group (e.g. `len10SI` for the group from 10 cm) |

Length groups are written as intervals, `[10,14)` or `[50,Inf)`, and age groups
as single ages or `[2,4]`. Gadget3 reads these directly, so the CSVs need no
attributes. Within a length distribution, write every length group of each
year and step, with zeros.

### model.R

``` mermaid
flowchart TD
  A[("<b>data/</b>g3_data.rds, model.R")]
  C[("<b>boot/data/g3_config/</b>params.csv<br/>(optional starting values)")]
  S1("model_assessment_G3.R")
  M1[("<b>model/assessment</b><br/>params, fit, retro_fit,<br/>iterative/, retro/")]
  R[("<b>boot/data</b><br/>reference_points.csv, tac.csv, maturity.csv")]
  S2("model_forecast_G3.R")
  M2[("<b>model/forecast</b><br/>forecast, forecast_F_range")]
  A --> S1
  C --> S1
  S1 --> M1
  M1 --> S2
  R --> S2
  S2 --> M2
  classDef boot fill:#cfd6e0,stroke:#8a96a8,color:#1f2933
  classDef data fill:#bcd4f0,stroke:#6f95c4,color:#1f2933
  classDef model fill:#b6e0d6,stroke:#5fa596,color:#1f2933
  class C,R boot
  class A data
  class M1,M2 model
```

- **Fit**: `gadgetutils::g3_iterative()` (iterative reweighting, with the
  likelihood components grouped by source) or, with
  `run_iterative <- FALSE`, a single `g3_optim()` with the weights in the
  parameters. The script prints the largest gradient as a convergence check.
- **Diagnostics**: analytical retrospective (`g3_retro()`, 5 years);
  leave-one-out (`g3_leaveout()`) and jitter (`g3_jitter()`) are off by
  default, as jitter is in the SAM template.
- **Forecast**: the fitted model is projected over the intermediate year, the
  advice year and the year after.
  - The intermediate year is at Fsq (the SAM template's rule from the last
    three years of Fbar), capped at the TAC.
  - For each catch scenario (as in the SAM template), the harvest rate in the
    advice year is solved with `uniroot` so that Fbar, or SSB at the start of
    the following year, meets the target. Recruitment in these runs is the
    geometric mean of `rec.years`.
  - Each scenario is then rerun `nosim` times with recruitment resampled from
    `rec.years`. These runs give the probability of SSB below Blim and the
    intervals in `tab_fc_*.csv`.
  - The catch options are the deterministic values.

Which analyses run, and the optimiser settings, are set in `config.R`.

### output.R

| Script | Writes |
|---|---|
| `output_assessment_G3.R` | `output/assessment`: tab_summary, natage, fatage, catage, wstock, wcatch, maturity, partab, mohns_rho, retro_summary, liktab, modtab, qtab |
| `output_forecast_G3.R` | `output/forecast`: tab_fc_\*, catch_options, ssb_blim_prob, Large_F_range_forecast, with the SAM template's names and columns |
| `output_FLStock_G3.R` | FLStock of the model estimates at age |
| `output_SAG_G3.R` | `output/sag`: SAG upload file |
| `output_ASD_G3.R` | `output/asd`: ASD upload file (as in the SAM template) |
| `output_qc.R` | `output/qc`: DATSU checks of the upload files (the SAM template's script, unchanged) |

### report.R

`report_assessment_G3.R` writes the gadgetplots figures (fit to each data set,
residuals, growth, selection, likelihood) to `report/assessment/gadgetplots`, and
writes the stock summary, retrospective and input plots and rounded tables.
`report_forecast_G3.R` is the SAM template's forecast report.

## Differences from the SAM template

- **No confidence intervals for the assessment.** The SAG file has point
  estimates only. Intervals would need a bootstrap of the data (resampling
  survey stations and samples), which needs the raw data. That is usually
  not something that can go in a public repository, so it is not part of the
  template.
- **Forecast uncertainty** comes from recruitment only.
- **One FLStock.** The model is fitted to length distributions and age-length
  keys, not to catch at age, so there is no FLStock of input data.
- **Discards.** The example has none; the catch options put all catch in
  landings.

## Known issues

- **SAG upload file.** icesSAG 1.6.6 `writeSAG()` overwrites the AA record
  with the AF records and writes row names. `output_SAG_G3.R` writes the two
  records itself. The fields are still in icesSAG's order, which is not that
  of the DATSU SAG format (dataset 126: `Low_Recruitment` before
  `Recruitment`, and 116 AA fields against icesSAG's 96). So
  `output/qc/datsu_checks.csv` reports the AA record as not checked and the AF
  record as failing. The SAM template uses the same `writeSAG()`.

## Adapting the template to a stock

1. Replace `boot/initial/data/g3_data` with the stock's data, in the format
   above. Then delete `utilities_simulate_example_G3.R`,
   `g3_data_truth.csv` and their entries in `boot/DATA.bib`.
2. Edit the model definitions in `boot/initial/data/model.R`.
3. Edit `utilities_model_G3.R`: settings (the survey fleets' steps, Fbar
   ages), stock actions, likelihood components, and starting values
   and bounds. Before fitting, run the model once
   at the starting values (`model$r_model(model$tmb_param)`): if the
   understocking component is large, the initial stock and recruitment are
   too small for the landings; raise `init.scalar`, lower `init.F` or raise
   `rec`; if SSB is far above the stock's known size, lower them.
   For immature and mature stocks, give each its own `g3_stock()` in
   `model.R`, with the species as the first name part and a maturity name
   part (`c(species = "fish", maturity = "imm")` and `maturity = "mat"`);
   SSB is then the mature stock. In `util_model_actions()`, recruit into the
   immature stock only, mature it into the mature one
   (`g3a_growmature(maturity_f =, output_stocks =)`,
   `g3a_age(output_stocks =)`), and share the growth, recruitment and weight
   parameters with `by_stock = "species"`. Parameters
   by age shared by stocks of different ages fail (the table is made for the
   first stock's ages): keep those by stock, or not by age.
4. Replace `maturity.csv`, `reference_points.csv`, `tac.csv` and
   `stock_info.csv`.
5. In `model_forecast_G3.R`, check `rec.years` and the intermediate-year
   assumption, and set `nosim` to 1000 for advice.
6. Optionally put last year's estimates (`output/assessment/partab.csv`,
   renamed to columns `switch` and `value`) in
   `boot/initial/data/g3_config/params.csv` as starting values.

## Example

`utilities_simulate_example_G3.R` made the example data, but is not part of
the assessment. It runs the model definitions of
`boot/initial/data/model.R` with known parameters and a known harvest rate. The data are sampled from that model run:
- multinomial length and age-length samples;
- length-group survey indices with lognormal error (CV 0.25).

The fit recovers the simulated stock: SSB and Fbar within 6% of the truth up
to 2020, and within 20% in the last years, where the data say least.
