# Cholera Case Line List Cleaning, Classification, and Visualization in R

## 📖 Overview
This repository contains an R workflow for cleaning, processing, classifying, and visualizing cholera case data exported from **DHIS2**.  
The script automates data wrangling, case classification, epidemic curve generation, summary tables, and spatial mapping of cases by district.

---

## 🧾 Abstract
During the 2022–2023 cholera outbreak in Lebanon, cases were reported through the District Health Information System 2 (DHIS2). We developed automated procedures in R computing language to improve completeness of routinely notified variables, apply case definition criteria, improve geographic accuracy and documentation of laboratory results. We developed R scripts for data cleaning, standardization, and reclassification, plotted epidemic curves and produced maps to display cholera incidence rates and rapid diagnostic test (RDT) coverage by district.  

Prior to cleaning, missingness reached 99.7% for inpatient status and 17–35% for other key variables. After cleaning, all fields were complete. Initially, 92.8% of cases were notified through DHIS2 as suspected and 7.2% as confirmed. Following reclassification, 40% were classified as suspected and 5.8% as confirmed. Laboratory data revealed that 5.8% of cases were culture positive, 2.2% RDT positive, and 65.1% had no documented testing. Among facility-entered cases (n = 5,953), 11.4% were reported from a different governorate than the patient’s residence.  

Integrating R-based analytics with DHIS2 enhanced data completeness, improved case classification, and enabled more accurate spatial and laboratory analysis. This combined approach provided a clearer epidemiological picture of the cholera outbreak, supporting data-driven public health decision-making and highlighting the value of integrating analytical tools with routine surveillance systems.

---
## 📂 Files Provided
- **`cas_before_cleaning_dummy.csv`** – Example dataset before cleaning (dummy data).  
- **`cas_after_cleaning_dummy.csv`** – Example dataset after cleaning (dummy data).  
- **`R_scripts/`** – Folder containing all R scripts for data cleaning, reclassification, plotting, and mapping.

---

## 🌐 Files Not Included / External Data Required
- Original DHIS2 export (restricted / sensitive).  
- Population data for calculating incidence rates.  
- Shapefiles for mapping districts.  

> **Note:** The provided dummy files allow running and testing the R scripts, but full analyses require access to original DHIS2, population, and shapefile datasets.

---


## 🛠 Requirements
- R (≥ 4.2.0)
- RStudio recommended
- Internet connection (if using DHIS2 API)

### R Packages
- **Data wrangling:** `tidyverse`, `dplyr`, `data.table`, `lubridate`
- **Tables & reporting:** `gtsummary`, `flextable`, `gt`, `janitor`
- **Visualization:** `ggplot2`, `plotly`, `EpiCurve`, `incidence`
- **Spatial mapping:** `sf`, `tmap`, `leaflet`
- **Web apps:** `shiny`, `shinydashboard`
- **Utilities:** `stringdist`, `fuzzyjoin`, `skimr`

---


## 📑 Workflow
1. **Load packages & connect to DHIS2 API** (optional, with credentials)  
2. **Import raw dataset** (`casescholera_dummy_raw.csv`)  
3. **Clean & process variables** (dates, factors, missing values, recoding)  
4. **Completeness assessment**  
5. **Epi curves & case classification**  
6. **Summary tables**  
7. **Spatial analysis & maps** (district-level incidence & RDTs)

---
## 📂 Data Dictionary
| Variable                                 | Description                                                      |
| ---------------------------------------- | ---------------------------------------------------------------- |
| **tea\_ch\_id\_code**                    | Unique identifier of the case (system-generated).                |
| **reporting\_date**                      | Date the case was reported in DHIS2.                             |
| **tea\_ch\_address**                     | Patient’s address as recorded in the system.                     |
| **tea\_ch\_locality**                    | Patient’s locality (village/town).                               |
| **tea\_ch\_caza**                        | Patient’s district (Caza).                                       |
| **tea\_ch\_lab\_result**                 | Laboratory result (e.g., positive, negative, pending, not done). |
| **tea\_ch\_event**                       | Event classification (suspected/confirmed).                      |
| **de\_ch\_s2\_watery\_diarrhea**         | Presence of watery diarrhea (Yes/No).                            |
| **de\_ch\_s3\_bloody\_diarrhea**         | Presence of bloody diarrhea (Yes/No).                            |
| **de\_ch\_s4\_diarrhea\_frequency\_day** | Number of diarrhea episodes per day.                             |
| **de\_ch\_s8\_dehydration**              | Presence of dehydration (Yes/No).                                |
| **de\_ch\_inpatient**                    | Whether the patient was admitted to hospital (Yes/No).           |
| **de\_cho\_ou\_death**                   | Recorded death outcome (Yes/No).                                 |
| **de\_cho\_duplicate**                   | Whether the record is a duplicate (Yes/No flag).                 |
| **de\_cho\_s2\_18\_culture**             | Stool culture test result.                                       |
| **incident\_date**                       | Date of symptom onset.                                           |
| **death**                                | Final death status (Yes/No).                                     |
| **iso\_year**                            | ISO epidemiological year.                                        |
| **iso\_week**                            | ISO epidemiological week.                                        |
| **epi\_week**                            | National epidemiological week.                                   |
---

## 🚀 Usage
```r
# Clone repo
git clone https://github.com/jounyabass/dhis2-r-cholera-analysis.git
cd cholera-cleaning-pipeline

