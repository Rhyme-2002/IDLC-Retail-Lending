# IDLC Retail Lending Dashboard

An interactive R Shiny dashboard for exploring monthly retail lending portfolio data, built as part of a Data Science assignment.

## Live Demo

[**Click here to open the dashboard**]([PASTE-YOUR-APP-LINK-HERE](https://rhyme-idlc-retail-lending.share.connect.posit.cloud))

## Overview

The dashboard presents the monthly portfolio data in a visual, interactive form, so that changes over time are easier to follow than in a raw CSV file.

## Project Structure

```
IDLC-Retail-Lending/
├── app.R                      # Shiny application
├── manifest.json              # R version and package versions for deployment
├── data/
│   └── portfolio_monthly.csv  # Monthly portfolio data
└── README.md
```

## Requirements

- R and RStudio
- The `shiny` package, plus the other packages loaded with `library()` in `app.R`

## Run Locally

1. Clone the repository:

   ```bash
   git clone https://github.com/Rhyme-2002/IDLC-Retail-Lending.git
   ```

2. Open the project folder in RStudio.

3. Install the required packages:

   ```r
   install.packages("shiny")   # add the other packages used in app.R
   ```

4. Start the app:

   ```r
   shiny::runApp()
   ```

## Data

The app uses `data/portfolio_monthly.csv`. Load it with a relative path:

```r
portfolio <- read.csv("data/portfolio_monthly.csv")
```

## Deployment (Posit Connect Cloud)

1. Generate the manifest from the project folder:

   ```r
   rsconnect::writeManifest(appPrimaryDoc = "app.R")
   ```

2. Commit and push `manifest.json` to GitHub.
3. In Posit Connect Cloud, publish from this repository and select `app.R` as the primary file.

## Author

**Abu Sufiun Rhyme**
GitHub: [@Rhyme-2002](https://github.com/Rhyme-2002)
