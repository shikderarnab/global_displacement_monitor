
# 🌍 Global Displacement Monitor (2015–2025)

[![Shiny App](https://img.shields.io/badge/Shinyapps.io-Live%20Demo-red?style=for-the-badge&logo=r)](https://arnabshikder.shinyapps.io/global_displacement_monitor/)
[![R-Shiny](https://img.shields.io/badge/Made%20with-R%20Shiny-blue?style=for-the-badge&logo=R)](https://shiny.posit.co/)
[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg?style=for-the-badge)](https://opensource.org/licenses/MIT)

An interactive, data-driven web dashboard built to analyze, map, and visualize global internal displacement trends. This project integrates displacement data caused by **natural disasters** and **conflict/violence** to give policy-makers, researchers, and users a clear view of how humanitarian crises evolve globally.

🚀 **Live Interactive App:** [Global Displacement Monitor on Shinyapps.io](https://arnabshikder.shinyapps.io/global_displacement_monitor/)

---

## 🎯 About The Project & Background

Internal displacement is one of the most pressing humanitarian challenges today. Every year, millions of people are forced to flee their homes due to severe climate events (floods, storms, droughts) or armed conflicts, yet remain within their country's borders as **Internally Displaced Persons (IDPs)**.

This project was created to:
1. **Compare Causes:** Bridge the gap between understanding *Disaster-driven* vs. *Conflict-driven* displacements.
2. **Track Regional Impact:** Highlight vulnerable regions, with a strong focus on high-risk Asian countries.
3. **Analyze Vulnerabilities:** Break down demographic metrics (Age and Gender) to identify affected children and elderly populations who require specialized aid.

---

## 📊 Data Source & Methodology

* **Primary Dataset:** Internal Displacement Monitoring Centre ([IDMC](https://www.internal-displacement.org/)) Global Internal Displacement Database.
* **Coverage:** Yearly historical statistics covering **2015 to 2025**.
* **Key Metrics Used:**
  * **New Displacements (Flow):** Total number of internal displacement events occurring within a given year.
  * **Ongoing IDP Stock:** The total cumulative population remaining displaced at the end of the year.
  * **SADD (Sex and Age Disaggregated Data):** Demographic breakdowns across various age brackets (`0-4`, `5-11`, `12-17`, `18-59`, `60+`).

---

## 💡 Key Features & Dashboard Structure

### 1. 📈 Dashboard Overview
* **Dynamic Value Boxes:** Key KPIs highlighting annual disaster displacement totals, conflict stocks, and top impacted nations in thousands ($K$).
* **Global Choropleth Map:** Interactive Plotly world map visualizing disaster severity by country.
* **Side-by-Side Comparisons:** Top 10 Disaster-affected vs. Top 10 Conflict-affected country rankings.
* **Displacement Share:** Donut chart contrasting cumulative Conflict vs. Disaster IDP stocks.

### 2. 📉 Detailed Trends
* **Asian Regional Focus:** Multi-country line chart tracking historical trends (2015–2025) for high-vulnerability nations (e.g., Bangladesh, India, Pakistan, Philippines, Viet Nam).
* **Cause Comparison:** Comparative bar visualization showing the dual impact of conflict and disaster per country.

### 3. 👥 Demographic Breakdown (SADD)
* **Age & Gender Distributions:** Pyramids and side-by-side bar plots filtering population by selected country and cause.
* **Targeted KPIs:** Focused monitoring on vulnerable age brackets: **Children (0–17 years)** and **Elderly (60+ years)**.

---

## 🛠 Tech Stack & R Packages

* **Frontend & Layout:** `shiny`, `shinydashboard`
* **Data Processing:** `dplyr`, `tidyr`, `readxl`
* **Visualization:** `ggplot2`, `plotly`, `scales`, `maps`
* **Deployment:** `rsconnect` (Hosted via [shinyapps.io](https://www.shinyapps.io/))

---

## 📁 Project Structure

```text
global_displacement_monitor/
├── app.R                  # Complete Shiny UI & Server Logic
├── data/
│   └── IDMC_Internal_Displacement_Conflict-Violence_Disasters.xlsx  # Processed Dataset
├── README.md              # Project Documentation & Insights
└── global_displacement_monitor.Rproj