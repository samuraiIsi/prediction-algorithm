# Prediction Algorithm Final Project

This project contains the Coursera Data Science Capstone final submission files.

## Public Submission Links

These are the two public links submitted for the Coursera final project:

- **Top-three Shiny app:** https://img-mgt.shinyapps.io/prediction-algorithm-top-three/
  - Interactive data product that accepts a multi-word phrase and returns one, two, or three ranked next-word predictions with probabilities.
- **Top-three RPubs slide deck:** https://rpubs.com/Isi/prediction-top-three
  - Five-slide presentation describing the app, the prediction algorithm, prototype performance, and the user experience.

- **Shiny app:** https://img-mgt.shinyapps.io/prediction-algorithm/
  - Interactive data product that accepts a multi-word phrase and predicts the next word.
- **RPubs slide deck:** https://rpubs.com/Isi/prediction-algorithm
  - Five-slide presentation describing the app, the prediction algorithm, and the user experience.

## Files

- `app.R`: Shiny app that accepts a phrase and predicts one next word.
- `Prediction_Algorithm_Pitch.Rpres`: five-slide R Studio Presenter deck for RPubs.

## Run Locally

```r
shiny::runApp()
```

Or from a terminal:

```r
Rscript run_app.R
```

## Submit

1. Deploy `app.R` to shinyapps.io from RStudio.
2. Publish `Prediction_Algorithm_Pitch.Rpres` to RPubs.
3. Submit both public links in the Coursera final project page.
