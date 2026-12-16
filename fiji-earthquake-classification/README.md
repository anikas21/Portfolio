# Seismic Activity Classification: Fiji Earthquakes (R)

Can we predict how strong an earthquake was from where it happened and how many stations recorded it?

Using R's built-in `quakes` dataset (1,000 earthquakes near Fiji since 1964), we grouped magnitudes into
**Low, Medium and High** classes and trained two classifiers on depth, latitude, longitude and the number
of reporting stations.

## Methods
- Exploratory charts (bar chart, pie chart, boxplots) to show the magnitude distribution and class imbalance
- **Decision tree** (`rpart`), pruned to reduce overfitting
- **Naive Bayes** (`klaR`, `naivebayes`)
- Model evaluation with **10-fold cross-validation** (`caret`)

## Results
- **73.7%** test accuracy
- **Station count** and **depth** were the strongest predictors of magnitude. Stronger quakes are
  recorded by more stations, which makes sense physically.

## Files
- `fiji.md`: the full analysis with all charts and model results (easiest to read on GitHub)
- `fiji.rmd`: the R Markdown source (open in RStudio and click Knit to re-run)

*Team project by Anika Sharma and Vrinda Surati.*
