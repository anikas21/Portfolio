# Anika Sharma: Data Science Portfolio

Data Science major (Statistics and Political Science minors) at Rutgers University, New Brunswick.
I like using data to answer questions about politics, policy and how organizations behave.

**Tools:** Python (pandas, scikit-learn, Streamlit) · R (Shiny, tidyverse, caret) · SQL / SQLite · Tableau · Git

---

## Projects

### 🏛️ [Corporate Risk & Policy Scanner](corporate-risk-scanner/) · Python
A Streamlit dashboard that pulls live news about a company, classifies each article into a compliance-risk
category (antitrust, data privacy, environmental, labor) with a TF-IDF text classifier, and writes an
executive risk brief with the Google Gemini API. Users can correct mistakes, and the model retrains on them.
- Logistic regression reached **80%** cross-validated accuracy, compared with 69% for a Random Forest
- Includes a demo mode that runs without API keys

`Python` `scikit-learn` `NLP` `Streamlit` `LLM APIs` `REST APIs`

### 🌪️ [Do Natural Disasters Change How Congress Votes on the Environment?](https://github.com/anikas21/disasters-congress-votes) · Python + SQL
Combined FEMA disaster declarations, Voteview roll-call votes and GovInfo bill data (2015–2024) into a
SQLite database to test whether members of Congress break from their party on environmental bills after
a disaster hits their state. Analyzed with charts, k-means clustering of states and a decision tree.
- **Finding:** party defections happen on only ~4% of these votes, and recent disasters barely change them
- *Team project with Arshika Sammidi · separate repo*

`Python` `SQLite` `pandas` `scikit-learn` `data pipelines`

### 🔎 [Misinformation Search Tracker](misinformation-tracker/) · R Shiny
An interactive R Shiny app analyzing five years of U.S. Google Trends search interest in ten
misinformation topics (election fraud, chemtrails, QAnon and others), with trend lines, state-level maps,
topic comparisons and the most-searched topic in each state.
- **[Live app](https://anikas21.shinyapps.io/misinformation-tracker/)**
- *Team project with Bornita Chowdhury ([her repo](https://github.com/bornitac/SocialMediaMisinfoTracker))*

`R` `Shiny` `Google Trends API` `data visualization` `maps`

### 🌡️ [Hotter Summers, Higher Bills](https://public.tableau.com/app/profile/anika.sharma1809/viz/HotterSummersHigherBills/TeamDashboard) · Tableau
An interactive Tableau Public dashboard that uses NOAA climate data for Middlesex County, NJ (1900–2026) to
ask whether New Jersey summers are getting more extreme, and what that means for air-conditioning demand
and families' energy bills.
- Every decade since the 1990s has been warmer than the 20th-century average in every summer month
- Yearly cooling demand rose from ~650–750 cooling degree days in the early 1900s to over 1,100 in the 2010s–2020s

`Tableau` `NOAA data` `data visualization` `storytelling`

### 🌏 [Seismic Activity Classification: Fiji Earthquakes](fiji-earthquake-classification/) · R
Decision tree and Naive Bayes classifiers that sort 1,000 Fiji earthquakes into low, medium and high
magnitude classes from depth, location and number of reporting stations.
- **73.7%** test accuracy after pruning and 10-fold cross-validation
- Station count and depth were the strongest predictors
- *Team project with Vrinda Surati*

`R` `rpart` `caret` `classification` `cross-validation`

---

📫 [anika.sharma2419@gmail.com](mailto:anika.sharma2419@gmail.com)
