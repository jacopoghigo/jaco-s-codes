# Coding Sample — Jacopo Ghigo

## Overview

This repository contains code samples from my research and coursework, demonstrating proficiency in **Stata** and **Python** for empirical economics.

---

## 1. Master Thesis: Undocumented Workers and Monopsony (Stata)

**File:** `stata/master_thesis_did_analysis.do`

Full empirical pipeline for my MSc thesis at Bocconi University (supervisor: Prof. Tito Boeri), studying the wage effects of Italy's 2009 immigration amnesty on domestic-sector workers using the ISMU Survey (2001–2021).

**Methods:**
- Difference-in-Differences with propensity-score reweighting (Stuart et al., 2014)
- Triple Difference-in-Differences (DDD)
- Event study designs
- Monopsony test via residual wage dispersion (Manning, 2003)
- Borjas-Edo spillover test on incumbent workers
- Placebo tests, threshold sensitivity, and heterogeneity analysis

**Skills demonstrated:** Panel data, causal inference (DiD/DDD/event study), propensity score methods, LaTeX table generation, publication-quality graphs.

---

## 2. CPS Labor Market Flows (Stata/Mata)

**Files:** `stata/cps_labor_flows.do`, `stata/time_aggregation.do`

Code for constructing worker transition rates from the Current Population Survey (CPS), based on Gertler, Huckfeldt & Trigari (2024) and Graves, Huckfeldt & Swanson (2024). Written during my RA position.

**Methods:**
- CPS panel linking using CPSIDV identifiers with the 4-8-4 rotation pattern
- Construction of labor market flow rates (E-U-N transitions) across industry sectors
- Continuous-time adjustment via matrix logarithm (eigendecomposition in Mata)
- Seasonal adjustment (X-13 ARIMA-SEATS)

**Skills demonstrated:** Large-scale survey data processing, Mata matrix programming, time-series methods.

---

## 3. Web Scraping and Data Collection (Python)

**File:** `python/colorado_dot_procurement.ipynb`

Jupyter notebook that scrapes and parses bid summary data from the Colorado Department of Transportation, built for an empirical economics problem set.

**Pipeline:**
1. Scrape bid summary PDF links from the Colorado DoT website (2023–2025)
2. Download 240 PDFs via Selenium (handling iframes and authentication)
3. Extract structured auction data using two approaches:
   - Regex-based parsing with `pdfplumber`
   - LLM-based extraction using Claude API with structured outputs (Pydantic schema)
4. Export clean CSV dataset

**Skills demonstrated:** Web scraping (requests, BeautifulSoup, Selenium), PDF parsing, API usage, data pipeline design.
