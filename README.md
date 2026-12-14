# Hotel Booking Cancellation Prediction (PUSL2076)

**Module:** PUSL2076 Data Programming in R, University of Plymouth
**Assessment:** Coursework C1, group data modelling project
**Group number:** 3
**Dashboard:** Run locally via `shiny::runApp("app.R")`

## Business problem
Hotels lose revenue when booked rooms are cancelled shortly before arrival. This project uses the
Hotel Booking Demand dataset (119,390 bookings from a city hotel and a resort hotel in Portugal,
2015-2017) to predict which bookings are likely to be cancelled, to segment bookings by behaviour,
and to support overbooking and deposit decisions.

## What the project does
1. `scripts/01_data_prep.R` loads and audits the data, cleans it, removes variables that leak the outcome, and creates new features.
2. `scripts/02_eda_visuals.R` creates the exploratory figures.
3. `scripts/03_classification_models.R` compares logistic regression and a tuned random forest.
4. `scripts/04_clustering.R` runs K-Means clustering and checks it with elbow and silhouette plots.
5. `app.R` is a Shiny dashboard with an overview, a data explorer, the segments and a live booking risk scorer.

## How to run
1. Open the project folder in RStudio (File > Open Project, or set the working directory to it).
2. `source("install_packages.R")` (only once)
3. `source("run_all.R")` (takes about 2 minutes; downloads the dataset automatically)
4. `shiny::runApp("app.R")`

## Files
| File | Purpose |
|---|---|
| `install_packages.R` | Installs the required packages |
| `run_all.R` | Runs scripts 01 to 04 in order |
| `scripts/` | The four analysis scripts |
| `app.R` | Shiny dashboard |
| `outputs/` | Tables, figures (`outputs/plots/`) and saved models created by the scripts |
| `report/PUSL2076_Final_Report.docx` | Written report |

## Group members
| Name | Index number | GitHub username | Main contributions |
|---|---|---|---|
| Thowfeek Ahamed | 27110189 | [@riffath14157-art](https://github.com/riffath14157-art) | Data preparation, exploratory visuals, repository management |
| J H Felthmann | 27109081 | [@hubird23774](https://github.com/hubird23774) | Classification modelling, clustering, Shiny dashboard & report |

## Generative AI use
This is Assisted Work. A generative AI assistant (Claude) was used to help draft code and report text, which the group ran, checked and edited. See Appendix B of the report and the signed AI declaration form.

## Data source
Antonio, N., de Almeida, A. and Nunes, L. (2019) 'Hotel booking demand datasets', Data in Brief, 22, pp. 41-49. Distributed via TidyTuesday (Mock and Bichat, 2020).
