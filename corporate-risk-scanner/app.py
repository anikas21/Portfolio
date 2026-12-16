"""
Corporate Risk & Policy Scanner
-------------------------------
Pulls recent news about a company, classifies each article into a compliance-risk
category with a TF-IDF text classifier, and writes an executive risk brief with
Google Gemini. Users can correct mistakes, which are saved to the training data
and used the next time the model trains (human-in-the-loop).

Author: Anika Sharma
"""

import html
import json
import os
from datetime import datetime

import altair as alt
import pandas as pd
import requests
import streamlit as st
from sklearn.ensemble import RandomForestClassifier
from sklearn.feature_extraction.text import TfidfVectorizer
from sklearn.linear_model import LogisticRegression
from sklearn.model_selection import StratifiedKFold, cross_val_score
from sklearn.pipeline import make_pipeline, make_union

# ---------------------------------------------------------------------------
# Settings
# ---------------------------------------------------------------------------
DATASET_FILE = "training_corpus.csv"
SAMPLE_FILE = "sample_articles.json"
DEFAULT_GEMINI_MODEL = "gemini-2.5-flash"

LOW_RISK = "Low Risk / Standard Corporate News"
CATEGORIES = {
    # name: (icon, color, short label)
    "Antitrust & Monopoly": ("⚖️", "#7C3AED", "Antitrust"),
    "Data Privacy & Regulation": ("🔒", "#2563EB", "Data Privacy"),
    "Environmental Violation": ("🌱", "#059669", "Environmental"),
    "Labor Rights Abuse": ("🛠️", "#D97706", "Labor"),
    LOW_RISK: ("✅", "#9CA3AF", "Low Risk"),
}
RISK_CATEGORIES = [c for c in CATEGORIES if c != LOW_RISK]
RISK_LEVEL_COLORS = {"LOW": "#059669", "MODERATE": "#D97706", "ELEVATED": "#EA580C", "HIGH": "#DC2626"}

# NewsAPI search strings: one query per category so each risk area gets coverage
SEARCH_TERMS = {
    "Antitrust & Monopoly": "antitrust OR monopoly OR FTC OR DOJ OR competition OR merger",
    "Data Privacy & Regulation": "privacy OR breach OR leak OR tracking OR surveillance OR GDPR",
    "Environmental Violation": "environmental OR emissions OR pollution OR climate OR greenwashing OR EPA",
    "Labor Rights Abuse": "labor OR union OR wage OR discrimination OR workplace OR strike",
    LOW_RISK: "launch OR product OR earnings OR revenue OR partnership",
}

# Simple tone rule: does the article describe an active problem or a fix/resolution?
MITIGATION_WORDS = ["settles", "settled", "resolves", "resolved", "agrees to", "commits", "invests",
                    "compliance program", "improves", "remediation", "dismissed", "cleared"]
ACTIVE_WORDS = ["breach", "leak", "violation", "investigation", "probe", "fined", "sued", "lawsuit",
                "alleged", "accused", "abuse", "theft", "discrimination", "cheating", "charged", "spill", "greenwashing", "misleading", "retaliat"]


def get_secret(name, default=""):
    """Read a key from .streamlit/secrets.toml, falling back to an environment variable."""
    try:
        if name in st.secrets:
            return st.secrets[name]
    except Exception:
        pass  # no secrets file at all
    return os.environ.get(name, default)


NEWS_API_KEY = get_secret("NEWS_API_KEY")
GEMINI_API_KEY = get_secret("GEMINI_API_KEY")
GEMINI_MODEL = get_secret("GEMINI_MODEL", DEFAULT_GEMINI_MODEL)

st.set_page_config(page_title="Corporate Risk Scanner", page_icon="🏛️", layout="wide")

st.markdown("""
<style>
.block-container { padding-top: 2rem; max-width: 1200px; }
.app-sub { color:#555; margin-top:-0.6rem; margin-bottom:1.2rem; }
.card { background:#FFFFFF; border:1px solid #E4E1DA; border-radius:12px; padding:18px 20px; margin-bottom:12px; }
.card h4 { margin:0 0 6px 0; font-size:1.05rem; line-height:1.35; }
.card a { color:#1F3A5F; font-size:0.85rem; text-decoration:none; font-weight:600; }
.card p { margin:8px 0 0 0; color:#333; font-size:0.93rem; }
.pill { display:inline-block; padding:2px 10px; border-radius:999px; font-size:0.75rem; font-weight:700;
        color:#fff; margin-right:6px; }
.pill-outline { display:inline-block; padding:1px 9px; border-radius:999px; font-size:0.75rem; font-weight:600;
        border:1px solid #CFCBC2; color:#444; margin-right:6px; background:#FAF8F5; }
.meta { color:#666; font-size:0.8rem; }
.brief { background:#16213A; color:#F5F5F5; border-radius:14px; padding:24px 26px; margin:6px 0 18px 0; }
.brief .eyebrow { font-size:0.72rem; letter-spacing:1.2px; text-transform:uppercase; color:#A9B4C8; font-weight:700; }
.brief .headline { font-size:1.35rem; font-weight:700; margin:6px 0 10px 0; line-height:1.3; color:#FFFFFF; }
.brief .summary { font-size:0.98rem; line-height:1.6; color:#E3E7EE; }
.brief .section { margin-top:16px; font-size:0.8rem; text-transform:uppercase; letter-spacing:1px; color:#A9B4C8; font-weight:700; }
.brief ul { margin:6px 0 0 0; padding-left:1.1rem; }
.brief li { margin-bottom:6px; color:#F0F2F6; line-height:1.5; }
.brief .level { float:right; padding:4px 12px; border-radius:999px; font-weight:800; font-size:0.78rem; color:#fff; }
.brief .cite { color:#A9B4C8; font-size:0.8rem; }
</style>
""", unsafe_allow_html=True)


# ---------------------------------------------------------------------------
# Machine learning: training data, model, evaluation
# ---------------------------------------------------------------------------
def load_corpus():
    return pd.read_csv(DATASET_FILE)


def corpus_version():
    """Changes whenever the CSV changes, so cached models retrain after a correction."""
    return os.path.getmtime(DATASET_FILE)


def build_pipeline(model_kind):
    # Word TF-IDF captures topic words; character n-grams handle plurals and word variants
    features = make_union(
        TfidfVectorizer(stop_words="english", sublinear_tf=True),
        TfidfVectorizer(analyzer="char_wb", ngram_range=(3, 5), sublinear_tf=True, min_df=2),
    )
    if model_kind == "Random Forest":
        clf = RandomForestClassifier(n_estimators=500, class_weight="balanced", random_state=42)
    else:
        clf = LogisticRegression(C=10, max_iter=2000)
    return make_pipeline(features, clf)


@st.cache_resource(show_spinner=False)
def train_model(model_kind, version):
    df = load_corpus()
    return build_pipeline(model_kind).fit(df["text"], df["category"])


@st.cache_data(show_spinner=False)
def evaluate_model(model_kind, version):
    """5-fold cross-validated accuracy on the labeled headlines."""
    df = load_corpus()
    folds = min(5, df["category"].value_counts().min())
    cv = StratifiedKFold(n_splits=folds, shuffle=True, random_state=42)
    scores = cross_val_score(build_pipeline(model_kind), df["text"], df["category"], cv=cv)
    return float(scores.mean())


def save_correction(text, category):
    df = load_corpus()
    if text in df["text"].values:
        df.loc[df["text"] == text, "category"] = category  # relabel an existing row
    else:
        df = pd.concat([df, pd.DataFrame([{"text": text, "category": category}])], ignore_index=True)
    df.to_csv(DATASET_FILE, index=False)


# ---------------------------------------------------------------------------
# News retrieval
# ---------------------------------------------------------------------------
@st.cache_data(ttl=900, show_spinner=False)
def fetch_news(company, api_key):
    """Returns (articles, error_message). Cached for 15 minutes to save API quota."""
    articles, seen, error = [], set(), None
    for terms in SEARCH_TERMS.values():
        try:
            r = requests.get(
                "https://newsapi.org/v2/everything",
                params={"q": f'"{company}" AND ({terms})', "language": "en", "pageSize": 6,
                        "sortBy": "publishedAt"},
                headers={"X-Api-Key": api_key},
                timeout=15,
            )
            data = r.json()
        except Exception as e:
            error = f"Could not reach NewsAPI ({type(e).__name__})."
            continue
        if data.get("status") != "ok":
            error = data.get("message", "NewsAPI returned an error.")
            continue
        for a in data.get("articles", []):
            url, title = a.get("url"), a.get("title")
            if not url or url in seen or not title or title == "[Removed]" or not a.get("description"):
                continue
            seen.add(url)
            articles.append({
                "title": title,
                "desc": a["description"],
                "source": (a.get("source") or {}).get("name", "Unknown"),
                "url": url,
                "published": (a.get("publishedAt") or "")[:10],
            })
    return articles, (error if not articles else None)


def load_sample_articles():
    with open(SAMPLE_FILE) as f:
        data = json.load(f)
    return data["company"], data["articles"]


# ---------------------------------------------------------------------------
# Classification
# ---------------------------------------------------------------------------
def tone_of(text, category):
    if category == LOW_RISK:
        return "Stable"
    t = text.lower()
    mitigating = sum(w in t for w in MITIGATION_WORDS)
    active = sum(w in t for w in ACTIVE_WORDS)
    return "Mitigation" if mitigating > active else "Active risk"


def classify(articles, model):
    texts = [f"{a['title']}. {a['desc']}" for a in articles]
    probs = model.predict_proba(texts)
    classes = list(model.classes_)
    results = []
    for i, (a, p) in enumerate(zip(articles, probs)):
        breakdown = dict(zip(classes, p))
        pred = classes[p.argmax()]
        results.append({**a, "id": i + 1, "text": texts[i], "pred": pred,
                        "confidence": float(p.max()), "breakdown": breakdown,
                        "tone": tone_of(texts[i], pred)})
    return results


def risk_level(results):
    """Rule-based overall level, used for the fallback brief and as a sanity check."""
    if not results:
        return "LOW"
    active = sum(r["tone"] == "Active risk" for r in results)
    share = active / len(results)
    if share >= 0.5 or active >= 8:
        return "HIGH"
    if share >= 0.3:
        return "ELEVATED"
    if active >= 1:
        return "MODERATE"
    return "LOW"


# ---------------------------------------------------------------------------
# AI executive brief
# ---------------------------------------------------------------------------
BRIEF_SCHEMA = {
    "type": "OBJECT",
    "properties": {
        "risk_level": {"type": "STRING", "enum": ["LOW", "MODERATE", "ELEVATED", "HIGH"]},
        "headline": {"type": "STRING"},
        "summary": {"type": "STRING"},
        "key_risks": {"type": "ARRAY", "items": {"type": "OBJECT", "properties": {
            "category": {"type": "STRING"},
            "finding": {"type": "STRING"},
            "article_ids": {"type": "ARRAY", "items": {"type": "INTEGER"}},
        }, "required": ["category", "finding", "article_ids"]}},
        "watch_next": {"type": "ARRAY", "items": {"type": "STRING"}},
    },
    "required": ["risk_level", "headline", "summary", "key_risks", "watch_next"],
}


def build_prompt(company, results):
    lines = [
        f"[{r['id']}] ({r['pred']}; model confidence {r['confidence']:.0%}; tone: {r['tone']}) "
        f"{r['title']} — {r['desc']} (Source: {r['source']}, {r['published']})"
        for r in results[:20]
    ]
    return f"""You are a corporate compliance risk analyst writing for an executive audience.
Write a risk brief about "{company}" using ONLY the numbered news articles below.

Rules:
- headline: one sentence (max 15 words) stating the single most important takeaway.
- summary: 2-3 plain-English sentences on the overall risk picture.
- key_risks: up to 4 items, most serious first. Each finding is one specific sentence naming what
  happened, and article_ids lists the article numbers that support it. Group by risk category.
  The classifier's labels can be wrong; use your own judgement about which category fits.
- watch_next: 2-3 short, concrete things to monitor (e.g., an upcoming ruling or regulator decision).
- risk_level: LOW, MODERATE, ELEVATED or HIGH based on severity and how many articles show active problems.
- Do not invent facts, numbers or events that are not in the articles. If coverage is mostly
  routine business news, say so and use LOW.

Articles:
{chr(10).join(lines)}"""


@st.cache_data(show_spinner=False)
def gemini_brief(company, prompt, api_key, model_name):
    """Returns (brief_dict, error_message)."""
    try:
        r = requests.post(
            f"https://generativelanguage.googleapis.com/v1beta/models/{model_name}:generateContent",
            headers={"Content-Type": "application/json", "x-goog-api-key": api_key},
            json={"contents": [{"parts": [{"text": prompt}]}],
                  "generationConfig": {"temperature": 0.2, "responseMimeType": "application/json",
                                       "responseSchema": BRIEF_SCHEMA}},
            timeout=45,
        )
        data = r.json()
        if "error" in data:
            return None, data["error"].get("message", "Gemini returned an error.")
        text = data["candidates"][0]["content"]["parts"][0]["text"]
        return json.loads(text), None
    except Exception as e:
        return None, f"Gemini request failed ({type(e).__name__})."


def fallback_brief(company, results):
    """Rule-based brief used when no Gemini key is set or the API call fails."""
    level = risk_level(results)
    risky = [r for r in results if r["pred"] != LOW_RISK]
    if not risky:
        return {"risk_level": "LOW",
                "headline": f"No compliance red flags in recent coverage of {company}.",
                "summary": f"All {len(results)} articles were classified as routine business news.",
                "key_risks": [], "watch_next": ["Re-run the scan periodically for new coverage."]}
    counts = pd.Series([r["pred"] for r in risky]).value_counts()
    top = counts.index[0]
    key_risks = []
    for cat in counts.index[:4]:
        items = sorted([r for r in risky if r["pred"] == cat], key=lambda r: -r["confidence"])
        key_risks.append({"category": cat,
                          "finding": f"{len(items)} article(s), led by: “{items[0]['title']}”",
                          "article_ids": [r["id"] for r in items[:3]]})
    active = sum(r["tone"] == "Active risk" for r in results)
    return {"risk_level": level,
            "headline": f"{CATEGORIES[top][2]} is the leading risk area for {company}.",
            "summary": (f"{len(risky)} of {len(results)} articles were flagged as compliance risks, "
                        f"{active} of them describing an active problem rather than a resolution."),
            "key_risks": key_risks,
            "watch_next": [f"Follow-up coverage on {CATEGORIES[c][2].lower()} issues" for c in counts.index[:2]]}


# ---------------------------------------------------------------------------
# Rendering helpers
# ---------------------------------------------------------------------------
def esc(s):
    return html.escape(str(s))


def pill(category):
    icon, color, label = CATEGORIES.get(category, ("•", "#6B7280", category))
    return f'<span class="pill" style="background:{color}">{icon} {esc(label)}</span>'


def render_brief(brief, source_label, company):
    level = brief.get("risk_level", "MODERATE")
    risks = "".join(
        f"<li>{pill(k.get('category', ''))} {esc(k.get('finding', ''))} "
        f"<span class='cite'>[{', '.join(str(i) for i in k.get('article_ids', []))}]</span></li>"
        for k in brief.get("key_risks", [])
    )
    watch = "".join(f"<li>{esc(w)}</li>" for w in brief.get("watch_next", []))
    st.markdown(f"""
<div class="brief">
  <span class="level" style="background:{RISK_LEVEL_COLORS.get(level, '#6B7280')}">{esc(level)} RISK</span>
  <div class="eyebrow">Executive risk brief · {esc(company)} · {esc(source_label)}</div>
  <div class="headline">{esc(brief.get('headline', ''))}</div>
  <div class="summary">{esc(brief.get('summary', ''))}</div>
  {'<div class="section">Key risks</div><ul>' + risks + '</ul>' if risks else ''}
  {'<div class="section">What to watch</div><ul>' + watch + '</ul>' if watch else ''}
</div>""", unsafe_allow_html=True)
    if brief.get("key_risks"):
        st.caption("Numbers in brackets refer to the article numbers below.")


def category_chart(results):
    df = pd.DataFrame({"Category": [CATEGORIES[r["pred"]][2] for r in results],
                       "Tone": [r["tone"] for r in results]})
    df = df.groupby(["Category", "Tone"]).size().reset_index(name="Articles")
    order = [CATEGORIES[c][2] for c in CATEGORIES]
    return alt.Chart(df).mark_bar(cornerRadiusEnd=4).encode(
        y=alt.Y("Category:N", sort=order, title=None, axis=alt.Axis(labelOverlap=False, labelLimit=200, labelFontSize=12)),
        x=alt.X("Articles:Q", title="Articles", axis=alt.Axis(tickMinStep=1)),
        color=alt.Color("Tone:N", scale=alt.Scale(domain=["Active risk", "Mitigation", "Stable"],
                                                    range=["#DC2626", "#F59E0B", "#9CA3AF"]),
                        legend=alt.Legend(orient="top", title=None)),
        tooltip=["Category", "Tone", "Articles"],
    ).properties(height=alt.Step(34))


def article_card(r):
    tone_color = {"Active risk": "#DC2626", "Mitigation": "#D97706", "Stable": "#6B7280"}[r["tone"]]
    st.markdown(f"""
<div class="card">
  <div style="margin-bottom:8px">{pill(r['pred'])}
    <span class="pill-outline">{r['confidence']:.0%} confidence</span>
    <span class="pill-outline" style="color:{tone_color};border-color:{tone_color}">{esc(r['tone'])}</span>
    <span class="meta">#{r['id']} · {esc(r['source'])}{' · ' + esc(r['published']) if r['published'] else ''}</span>
  </div>
  <h4>{esc(r['title'])}</h4>
  <a href="{esc(r['url'])}" target="_blank">Read on {esc(r['source'])} →</a>
  <p>{esc(r['desc'])}</p>
</div>""", unsafe_allow_html=True)


# ---------------------------------------------------------------------------
# Sidebar: model settings and status
# ---------------------------------------------------------------------------
version = corpus_version()
with st.sidebar:
    st.markdown("### ⚙️ Model")
    model_kind = st.radio("Classifier", ["Logistic Regression", "Random Forest"],
                          help="Both use TF-IDF word + character features. Compare their accuracy below.")
    with st.spinner("Training model..."):
        model = train_model(model_kind, version)
        acc = evaluate_model(model_kind, version)
    corpus = load_corpus()
    st.metric("Cross-validated accuracy", f"{acc:.0%}", help="5-fold cross-validation on the labeled headlines.")
    st.caption(f"Trained on {len(corpus)} labeled headlines.")
    st.markdown("### 🔌 Connections")
    st.markdown(f"{'🟢' if NEWS_API_KEY else '⚪'} NewsAPI {'connected' if NEWS_API_KEY else '— demo data only'}")
    st.markdown(f"{'🟢' if GEMINI_API_KEY else '⚪'} Gemini {'(' + GEMINI_MODEL + ')' if GEMINI_API_KEY else '— rule-based brief'}")
    if not (NEWS_API_KEY and GEMINI_API_KEY):
        st.caption("Add keys in `.streamlit/secrets.toml` (see README).")

# ---------------------------------------------------------------------------
# Main page
# ---------------------------------------------------------------------------
st.title("🏛️ Corporate Risk & Policy Scanner")
st.markdown('<div class="app-sub">Scan live news about any company, flag compliance risks by category, '
            'and get an AI-written executive brief.</div>', unsafe_allow_html=True)

tab_scan, tab_train, tab_about = st.tabs(["🔎 Scanner", "🧠 Teach the model", "ℹ️ How it works"])

with tab_scan:
    with st.form("scan_form", border=False):
        c1, c2 = st.columns([5, 1])
        company = c1.text_input("Company", placeholder="Company name, e.g. Amazon, Tesla, Starbucks",
                                label_visibility="collapsed")
        run = c2.form_submit_button("Run scan", type="primary", width="stretch")
    demo = st.button("No API key? Try it with sample data →", type="tertiary")

    if run or demo:
        if demo:
            company, articles = load_sample_articles()
            error = None
        elif not company.strip():
            st.warning("Enter a company name first.")
            articles, error = [], "skip"
        else:
            company = company.strip()
            if not NEWS_API_KEY:
                articles, error = [], "No NewsAPI key found. Add one to .streamlit/secrets.toml, or try the sample data."
            else:
                with st.spinner(f"Pulling recent coverage of {company}..."):
                    articles, error = fetch_news(company, NEWS_API_KEY)
        if error and error != "skip":
            st.error(error)
        elif articles:
            results = classify(articles, model)
            brief, source_label, brief_error = None, "Rule-based summary", None
            if GEMINI_API_KEY:
                with st.spinner("Writing executive brief with Gemini..."):
                    brief, brief_error = gemini_brief(company, build_prompt(company, results),
                                                      GEMINI_API_KEY, GEMINI_MODEL)
                if brief:
                    source_label = f"AI-generated ({GEMINI_MODEL})"
            if not brief:
                brief = fallback_brief(company, results)
            st.session_state["scan"] = {"company": company, "results": results, "brief": brief,
                                        "source": source_label, "brief_error": brief_error,
                                        "model": model_kind, "time": datetime.now().strftime("%b %d, %Y %I:%M %p")}
        elif error != "skip":
            st.info(f"No recent coverage found for '{company}'. Try a different spelling.")

    scan = st.session_state.get("scan")
    if scan:
        results = scan["results"]
        render_brief(scan["brief"], scan["source"], scan["company"])
        if scan["brief_error"]:
            st.caption(f"Gemini unavailable ({scan['brief_error']}), so a rule-based summary is shown.")

        flagged = [r for r in results if r["pred"] != LOW_RISK]
        active = sum(r["tone"] == "Active risk" for r in results)
        top = pd.Series([r["pred"] for r in flagged]).value_counts().index[0] if flagged else None
        m1, m2, m3, m4 = st.columns(4)
        m1.metric("Articles scanned", len(results))
        m2.metric("Risk alerts", len(flagged))
        m3.metric("Active issues", active, help="Flagged articles describing an ongoing problem, not a resolution.")
        m4.metric("Top risk area", CATEGORIES[top][2] if top else "None")

        left, right = st.columns([3, 2])
        with left:
            st.markdown("##### Articles by risk category")
            st.altair_chart(category_chart(results), width="stretch")
        with right:
            st.markdown("##### Export")
            report = pd.DataFrame([{
                "#": r["id"], "Headline": r["title"], "Source": r["source"], "Published": r["published"],
                "Risk category": r["pred"], "Confidence": round(r["confidence"], 3), "Tone": r["tone"], "URL": r["url"],
            } for r in results])
            st.download_button("📥 Download report (CSV)", report.to_csv(index=False).encode("utf-8"),
                               file_name=f"risk_report_{scan['company'].replace(' ', '_')}.csv",
                               mime="text/csv", width="stretch")
            st.caption(f"Scanned {scan['time']} · classifier: {scan['model']}")

        st.markdown("### 📰 Articles")
        options = ["All categories"] + [c for c in CATEGORIES if any(r["pred"] == c for r in results)]
        choice = st.selectbox("Filter", options, label_visibility="collapsed")
        shown = sorted([r for r in results if choice == "All categories" or r["pred"] == choice],
                       key=lambda r: (r["pred"] == LOW_RISK, -r["confidence"]))
        for r in shown:
            article_card(r)
            with st.expander("Model probabilities"):
                for cat, p in sorted(r["breakdown"].items(), key=lambda kv: -kv[1]):
                    st.progress(float(p), text=f"{CATEGORIES[cat][2]} — {p:.0%}")
    elif not (run or demo):
        st.info("Enter a company above to run a scan.")

with tab_train:
    st.markdown("### Correct the model")
    st.markdown("If an article is in the wrong category, fix it here. The correction is saved to "
                "`training_corpus.csv` and the model retrains immediately.")
    scan = st.session_state.get("scan")
    if scan:
        results = scan["results"]
        labels = [f"#{r['id']} · {r['title']}" for r in results]
        pick = st.selectbox("Article", range(len(results)), format_func=lambda i: labels[i])
        r = results[pick]
        st.markdown(f"Model says: {pill(r['pred'])} ({r['confidence']:.0%} confidence)", unsafe_allow_html=True)
        new_cat = st.selectbox("Correct category", list(CATEGORIES), index=list(CATEGORIES).index(r["pred"]))
        if st.button("Save correction and retrain", type="primary"):
            save_correction(r["text"], new_cat)
            st.cache_resource.clear()
            st.cache_data.clear()
            st.session_state.pop("scan", None)
            st.success("Saved. The model has been retrained — run the scan again to see the update.")
    else:
        st.info("Run a scan first, then come back here to correct any mistakes.")

    st.markdown("#### Training data")
    counts = corpus["category"].value_counts().rename_axis("Category").reset_index(name="Examples")
    st.dataframe(counts, hide_index=True, width="stretch")

with tab_about:
    st.markdown("""
### How it works
1. **Collect.** For the company you enter, the app runs one NewsAPI search per risk area
   (antitrust, privacy, environmental, labor, routine news) and removes duplicate articles.
2. **Classify.** Each headline + description is turned into TF-IDF features (words and character
   n-grams) and labeled by a scikit-learn classifier trained on hand-labeled headlines. You can
   switch between Logistic Regression and Random Forest in the sidebar and compare their
   cross-validated accuracy.
3. **Tone.** A simple rule separates articles about *active* problems (lawsuits, breaches, fines)
   from articles about *mitigation* (settlements, fixes).
4. **Brief.** The labeled articles go to Google Gemini, which returns a structured brief (risk level,
   headline, key risks with article citations, what to watch). Without a key, a rule-based summary is used.
5. **Learn.** Corrections in *Teach the model* are added to the training data and the model retrains.

**Limitations:** the training set is small, so expect misclassifications on unusual headlines, and
NewsAPI's free plan only covers about the last month of articles.
""")
