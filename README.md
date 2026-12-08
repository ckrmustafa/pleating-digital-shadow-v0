# Digital Shadow-Based Quality and Energy Monitoring for a Pleating Roller (v0)

[![License: MIT](https://img.shields.io/badge/License-MIT-blue.svg)](LICENSE)
[![R](https://img.shields.io/badge/R-4.6.1-276DC3.svg)](https://www.r-project.org/)
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.24973985.svg)](https://doi.org/10.5281/zenodo.24973985)

Open-source software prototype, synthetic verification data, and 600 DPI figures accompanying the conceptual study:

> **Digital Shadow-Based Quality and Energy Monitoring for a Pleating Roller: Conceptual Architecture and Interactive Prediction Prototype**  
> *(Pliseleme Merdanesi için Dijital Gölge Tabanlı Kalite ve Enerji İzleme: Kavramsal Mimari ve Etkileşimli Öngörü Prototipi)*

---

## Authors

| Author | Affiliation | Email | ORCID |
| :--- | :--- | :--- | :--- |
| **Mustafa Çakır** *(Corresponding Author)* | Iskenderun Technical University, Iskenderun Vocational School, Dept. of Electronics and Automation | mustafa.cakir@iste.edu.tr | [0000-0002-1794-9242](https://orcid.org/0000-0002-1794-9242) |
| **Fırat Duman** | Iskenderun Technical University, Iskenderun Vocational School, Dept. of Electronics and Automation | firat.duman@iste.edu.tr | [0000-0002-2412-9867](https://orcid.org/0000-0002-2412-9867) |
| **Mert Dertsiz** | MERDER Machinery and Automation (Mechatronics Technology), Iskenderun, Turkey | merderotomasyon@outlook.com | [0009-0003-1479-9327](https://orcid.org/0009-0003-1479-9327) |
| **Selçuk Mıstıkoğlu** | Iskenderun Technical University, Faculty of Engineering, Dept. of Mechanical Engineering | selcuk.mistikoglu@iste.edu.tr | [0000-0003-2985-8310](https://orcid.org/0000-0003-2985-8310) |

---

## Overview (EN / TR)

**English:**  
This repository provides the interactive **R-Shiny Digital Shadow v0** prototype mapped to the **ISO 23247-2** reference architecture for a laboratory-scale automotive filter pleating roller testbed. Under the Kritzinger et al. (2018) taxonomy, the system operates as a human-in-the-loop **digital shadow**: sensor features flow automatically and unidirectionally from the physical testbed to the digital environment, while all machine setting adjustments remain with the operator.

Prior to physical testbed trials, the analytical pipeline is verified using an explicitly specified synthetic data generator scaled to workshop induction motor power (1.3-2.1 kW; 0.82-1.70 Wh/m) and roller-shaft vibration harmonics (`f_m = v / (60 * pi * D)`, `D = 120 mm`), together with a **known-truth OLS parameter recovery test**. Once physical trials are completed, real experimental CSV datasets can be uploaded directly into the same R-Shiny interface without modifying the code.

**Türkçe:**  
Bu depo, otomotiv filtre pliseleme sürecine yönelik laboratuvar ölçekli bir test düzeneği için **ISO 23247-2** referans mimarisine eşlenmiş etkileşimli **R-Shiny Dijital Gölge v0** prototipini, tekrarlanabilir doğrulama tablolarını ve 600 DPI şekilleri içermektedir. Sistem, karar yetkisinin operatörde tutulduğu tek yönlü veri akışlı bir **dijital gölge** olarak tasarlanmıştır. Fiziksel deneyler tamamlanmadan önce yazılım boru hattı, atölye motor gücü ölçeğine (1,3-2,1 kW) ve merdane mili harmoniklerine ayarlanmış sentetik veri üreteci ile bilinen gerçeği geri bulma (parameter recovery) testi üzerinden doğrulanmıştır. Gerçek deneysel CSV dosyaları tamamlandığında aynı arayüze doğrudan yüklenerek analiz edilebilir.

---

## Key Features of the R-Shiny Prototype

1. **Dual Data Mode & Schema Validation:** Runs on reproducible synthetic verification data (`Seed = 2026`) or user-uploaded experimental CSV files with mandatory column validation (`validate(need(...))`).
2. **Known-Truth Parameter Recovery Test:** Verifies OLS recovery of active power generator parameters and residual noise standard deviation within 95% confidence intervals.
3. **Standard Taguchi L9 S/N & ANOVA:** Computes trial-level S/N ratios (across 3 replicates per trial) before averaging by factor level, paired with full ANOVA tables and percentage contributions.
4. **Prediction Models & What-If Scenario Analysis:** Compares quadratic linear regression (`LM`), decision tree (`CART / rpart`), and random forest (`RF`), plots smooth 2D response surfaces, and logs operator scenario comparisons.
5. **Vibration Condition Monitoring:** Evaluates four mechanical states (`Normal`, `Unbalance`, `Misalignment`, `Bearing_Looseness`) with exact Clopper-Pearson 95% confidence intervals, normalized Mean Decrease Gini (RF), and `rpart` variable importance (CART).
6. **Publication-Ready Exports:** Exports 600 DPI PNG figures, CSV tables, and a single-click Master Excel workbook (`.xlsx`) containing all tables and `R Session Info`.

---

## Repository Structure

```text
pleating-digital-shadow-v0/
├── README.md                                          # Project documentation (EN/TR)
├── CITATION.cff                                       # Citation metadata (auto-read by GitHub & Zenodo)
├── .zenodo.json                                       # Zenodo archive metadata
├── LICENSE                                            # MIT License
├── .gitignore                                         # Standard R / RStudio ignore rules
├── install_packages.R                                 # Dependency installation script
├── app_v6_en.R                                        # Interactive R-Shiny app (English edition)
├── app_v6.R                                           # Interactive R-Shiny app (Turkish edition)
├── data/
│   ├── Pliseleme_Bildiri_Tum_Tablolar_v5_Seed2026.xlsx # Master R 4.6.1 verification workbook
│   ├── sample_SetA_Seed2026_EN.csv                    # Set A CSV template (English factor labels)
│   ├── sample_SetB_Seed2026_EN.csv                    # Set B CSV template (English fault labels)
│   ├── sample_SetA_Seed2026_TR.csv                    # Set A CSV template (Turkish factor labels)
│   └── sample_SetB_Seed2026_TR.csv                    # Set B CSV template (Turkish fault labels)
└── figures/
    ├── en/                                            # 600 DPI English manuscript figures (Fig. 1-5)
    └── tr/                                            # 600 DPI Turkish manuscript figures (Sekil 1-5)
```

---

## Quick Start

### 1. Install Dependencies

Open R or RStudio and run:

```r
source("install_packages.R")
```

### 2. Launch the Interactive Application

For the **English** edition:

```r
shiny::runApp("app_v6_en.R")
```

For the **Turkish** edition:

```r
shiny::runApp("app_v6.R")
```

---

## Reproducibility Environment

All verification tables and figures in the manuscript were generated with `Seed = 2026` using:

- **R:** `4.6.1 (2026-06-24 ucrt)`
- **shiny:** `1.14.0`
- **ggplot2:** `4.0.3`
- **rpart:** `4.1.27`
- **randomForest:** `4.7.1.2`

> **Important Note:** All synthetic datasets included here (`Seed = 2026`) are strictly for software and analytical pipeline verification and do **not** represent empirical measurements from the physical testbed. Linear regression (`lm`) and ANOVA results are deterministic for a given dataset, whereas `randomForest` outputs may exhibit minor variations across different R or package versions.

---

## Experimental CSV Schema (for Future Physical Trials)

When switching the app to **Upload Experimental CSV** mode:

- **Set A (Taguchi L9 Quality & Energy):** `Speed`, `Gap`, `Humidity`, `PaperType`, `Replicate`, `Power_W`, `Energy_Wh_m`, `PitchError_mm`, `QualityScore`
- **Set B (Vibration Condition Monitoring):** `Condition`, `Speed`, `Replicate`, `RMS_X`, `RMS_Y`, `RMS_Z`, `Kurtosis`, `PeakFreq_Hz`

Reference templates are provided inside the `data/` directory.

---

## How to Cite

If you use this software or experimental protocol, please cite the repository via the GitHub **"Cite this repository"** button (`CITATION.cff`) or the archived Zenodo release (https://doi.org/10.5281/zenodo.24973985):

```bibtex
@software{cakir2026pleating,
  author       = {Çakır, Mustafa and Duman, Fırat and Dertsiz, Mert and Mıstıkoğlu, Selçuk},
  title        = {Digital Shadow-Based Quality and Energy Monitoring for a Pleating Roller: R-Shiny Prototype (v0)},
  year         = {2026},
  version      = {v0.6.0},
  publisher    = {Zenodo},
  doi          = {10.5281/zenodo.24973985},
  url          = {https://doi.org/10.5281/zenodo.24973985}
}
```

---

## Acknowledgements

The authors thank **MERDER Machinery and Automation** (Iskenderun, Turkey) for workshop infrastructure and mechanical design support. During the preparation of the manuscript, statistical verification checks, and development of the interactive R-Shiny prototype, **Google Gemini** and **Anthropic Claude** were utilized for structural editing, language refinement, drawing of flowcharts and conceptual architecture diagrams (Figures 1 and 2), code review, and software prototyping support; all technical formulations, visual contents, statistical verifications, and code audits were independently reviewed and verified by the authors.
