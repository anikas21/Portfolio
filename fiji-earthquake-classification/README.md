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
- `fiji.rmd`: full analysis (open in RStudio and run all chunks)
- `Data 101 Project- Anika Sharma and Vrinda Surati.pdf`: project report

*Team project by Anika Sharma and Vrinda Surati.*
