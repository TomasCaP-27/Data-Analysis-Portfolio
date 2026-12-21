# Data Analysis Portfolio

Psychologist and Human Talent Analyst using data to understand behavior and turn information into decisions. Google Data Analytics Professional Certificate.

This repository contains data analysis projects focused on exploratory data analysis, data cleaning, visualization, and insight generation using real-world datasets.

The main goal of this portfolio is to showcase my analytical skills, workflow, and ability to communicate insights through data.

---

## Tools & Technologies

- SQL (GoogleSQL)
- R (tidyverse, readxl, ggplot2, ggrepel)
- Tableau Public
- Excel
- Git & GitHub

---

## Projects

### Santa Fe Performance Analysis (2022–2025)
Analysis of the performance of Independiente Santa Fe across four seasons (201 official matches), covering league (Liga BetPlay) and international (CONMEBOL) competitions. Copa Colombia and friendly matches are excluded.

**Key topics:**
- Team performance by season
- Home vs away performance
- Coach efficiency (PPP vs win percentage)
- Key offensive players (GA/90)

**Key findings:**
- The team earned **1.88 points per match at home vs. 1.22 away**; the away gap is mainly defensive.
- The best season (2024, 1.75 points per match) came from **conceding less** (0.79 goals per match), not from scoring more.
- Coaches and players with very small samples are flagged rather than ranked as equals.

**Links:**
- 💻 [Analysis notebook (R)](santa-fe-performance-analysis/scripts/eda-independiente-santa-fe-2022-2025.ipynb)
- 📊 [Interactive Tableau dashboard](https://public.tableau.com/app/profile/tom.s.cairasco.parra/viz/RendimientodeIndependienteSantaFe-Temporadas2022a2025/RendimientodeIndependienteSantaFe)

---

### Divvy Bikes Usage Analysis (2024)
Exploratory and descriptive analysis of Divvy Bikes trip data for the year 2024, focused on usage patterns, seasonality, and rider behavior.

The project is based on a large-scale dataset (5M+ records) consolidated using SQL due to data volume constraints. The analysis was conducted using R, with final insights presented through Tableau visualizations and a stakeholder-oriented presentation.

**Key topics:**
- Seasonal and monthly usage trends
- Differences between member and casual riders
- Trip volume and duration by day of the week
- Data aggregation for business intelligence tools

**Key findings:**
- A typical casual trip lasts **12 minutes vs. 8** for members.
- Members ride most on weekdays (consistent with commuting); casual riders ride most on **weekends**, when their trips are also longest.
- Casual demand peaks from **June to September**, reaching 14 times its January level.

**Links:**
- 💻 [Analysis notebook (R)](divvy-bikes-2024-analysis/script/r-analysis-casual-vs-member-cyclistic-trends.ipynb)
- 📊 [Tableau visualizations](https://public.tableau.com/app/profile/tom.s.cairasco.parra/viz/AnlisisCiclistico-TomsC_P_/Hoja3)

**Notes:**
- Raw data is not redistributed due to licensing and size considerations
- The processed dataset is hosted externally (Kaggle)

---

## Why this matters for People Analytics

The same methods apply directly to people data:
- **Comparing leaders fairly** with averages and minimum tenure, as with the coaches.
- **Productivity normalized by time worked**, as with output per 90 minutes.
- **Segmenting groups by behavior**, such as permanent staff vs. contractors or new hires vs. tenured employees.
- **Using medians for skewed data** such as salaries, tenure or absence days.
- **Seasonality** in hiring, turnover and absenteeism.

---

## Contact & Profiles

- Email: tomascairascoparra@gmail.com
- LinkedIn: https://www.linkedin.com/in/tomascairasco
- Kaggle: https://www.kaggle.com/tomscapa

## License

This repository is licensed under the MIT License.


