# 🏛️ Corporate Risk & Policy Scanner

A Streamlit dashboard that scans recent news about a company, flags **compliance risks**
(antitrust, data privacy, environmental, labor) with a machine-learning text classifier,
and produces an **AI-written executive risk brief** using Google Gemini.

![Executive brief](docs/screenshot-brief.png)
![Results dashboard](docs/screenshot-results.png)

## What it does

- **Live news collection.** Queries [NewsAPI](https://newsapi.org) once per risk area and removes duplicate articles.
- **ML classification.** TF-IDF word and character n-gram features feed a scikit-learn classifier
  (Logistic Regression or Random Forest, selectable in the sidebar). Each article gets a category,
  a confidence score, and a full probability breakdown.
- **Active vs. mitigated.** A rule-based tone check separates ongoing problems (lawsuits, breaches, fines)
  from resolutions (settlements, fixes).
- **AI executive brief.** The classified articles are sent to Gemini, which returns structured JSON
  (overall risk level, headline, key risks with article citations, items to watch). The prompt
  restricts the model to the supplied articles to limit hallucination. If no key is set, the app
  builds a rule-based brief instead.
- **Human-in-the-loop learning.** Users can correct a misclassified article. The correction is saved
  to `training_corpus.csv` and the model retrains immediately.
- **Export.** Download the full scan as a CSV report.

## Model performance

5-fold stratified cross-validation on 151 labeled headlines (about 30 per category):

| Classifier | Features | Accuracy |
|---|---|---|
| Logistic Regression | TF-IDF words + character n-grams | **80%** |
| Random Forest (500 trees) | TF-IDF words + character n-grams | 69% |
| Random Forest | TF-IDF words only | 63% |

Logistic regression works better here because the data is small and the TF-IDF features are sparse
and high-dimensional, which suits linear models. Adding character n-grams helped both models by
matching word variants (e.g., *monopoly / monopolize*).

**Limitations:** the training headlines are hand-written examples, so accuracy on real-world news
will be lower than the cross-validation score. More labeled real headlines (which the correction
feature collects over time) would make the model better.

## Tech stack

Python · Streamlit · scikit-learn · pandas · Altair · NewsAPI · Google Gemini API

## Run it locally

```bash
git clone https://github.com/anikas21/Portfolio.git
cd Portfolio/corporate-risk-scanner
python3 -m venv .venv
source .venv/bin/activate          # Windows: .venv\Scripts\activate
pip install -r requirements.txt
streamlit run app.py
```

**No API keys?** Click **"Try it with sample data"**. It runs the full pipeline on made-up articles
about a fictional company.

**To use live news and AI briefs**, copy `.streamlit/secrets.toml.example` to `.streamlit/secrets.toml`
and add your free keys from [NewsAPI](https://newsapi.org) and
[Google AI Studio](https://aistudio.google.com/apikey). `secrets.toml` is git-ignored, so keys are never
committed.

## Project structure

```
app.py                         # Streamlit app: data collection, model, AI brief, UI
training_corpus.csv            # labeled headlines (grows as users submit corrections)
sample_articles.json           # fictional demo data for running without API keys
.streamlit/config.toml         # theme
.streamlit/secrets.toml.example
requirements.txt
```

---
Built by Anika Sharma · Data Science, Rutgers University
