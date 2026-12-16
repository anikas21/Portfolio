# Social Media Misinformation Tracker (R Shiny)

An interactive R Shiny app that shows how Americans' search interest in ten well-known misinformation topics changed over five years (Dec 2020 – Dec 2025), and where in the country each topic gets searched most.

**[Open the live app](https://anikas21.shinyapps.io/misinformation-tracker/)**

Built with Bornita Chowdhury ([her repo](https://github.com/bornitac/SocialMediaMisinfoTracker)).

## What you can do in the app

- **Trend over time:** pick a topic and see how its search interest rose and fell week by week
- **Single topic map:** a state-by-state map of where that topic is searched most
- **Comparison graph:** plot two topics together, with a summary of how much more popular one is than the other
- **Most popular topic map:** see which of the ten topics leads in each state

## Topics

COVID vaccine side effects · election fraud 2016 · flat Earth · chemtrails · climate change hoax · QAnon · Big Pharma hiding cures · 9/11 conspiracy · Pizzagate · the Mandela Effect (Froot Loops)

## Data

All data comes from [Google Trends](https://trends.google.com) for the United States. Values are relative search interest on a 0–100 scale, not raw search counts.

- `CSV/`: weekly search interest over time for each topic
- `Map CSV/`: search interest by state for each topic

`explore_gtrendsR_api.R` is an earlier attempt to pull the same data through the `gtrendsR` package. The final app uses the CSV exports from the Google Trends website instead.

## Run it locally

In R or RStudio:

```r
install.packages(c("shiny", "tidyverse", "sf", "leaflet", "maps"))
shiny::runApp("misinformation-tracker")
```

Run this from the folder that contains `misinformation-tracker`, or open `misinformation-tracker.Rproj` and run `app.R`.

## Built with

R, Shiny, tidyverse, ggplot2, Leaflet, sf
