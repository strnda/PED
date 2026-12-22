# Skin Effect Explorer

Interactive Shiny app for evaluating the **skin effect** of a water well from a constant-rate pumping test.
Built for the course *Presentation of Environmental Data* (FŽP, CZU Prague).

The app compares two ways of estimating the skin factor **W**:

| | Method | Uses | Needs |
|---|---|---|---|
| **A** | Cooper–Jacob with the skin factor inserted | late time (radial flow) | a long test |
| **B** | Kahuda & Pech (2020), Eq. 34 | early time (wellbore storage) | only the first minutes |

## Run it

1. Open `app.R` in RStudio.
2. Click **Run App**.

The packages it needs are `shiny`, `bslib`, `plotly` and `DT`.

## Folder contents

```
app.R             user interface and server
R/hydraulics.R    analytical solution (Stehfest inversion), Methods A and B
R/plots.R         plotly helpers
data/tests.csv    metadata and true parameters of the 6 tests
data/A1.csv ...   logger records: time, water levels in both wells, Q
```

## Data

**All data are synthetic.** They are generated from the analytical solution for a well with
wellbore storage and skin, then degraded with a logger schedule, sensor noise and resolution,
pumping-rate fluctuation and logger drop-outs. The wells are fictitious.

| Test | Scenario | True W |
|---|---|---|
| A1 | Well A, before rehabilitation | 12 |
| A2 | Well A, after rehabilitation | 4 |
| B1 | Well B, 630 mm large-diameter well | 11 |
| C1 | Well C, 30-min test that never reaches the late straight line | 25 |
| M0 | Physical model, clean screen | 0 |
| M1 | Physical model, low-K sleeve (reference W from Hawkins) | 6.39 |


## Validation of the solver

| Check | Result |
|---|---|
| Early time vs s = Qt/C | error < 0.2 % |
| Late time vs Cooper–Jacob with skin | error < 0.03 % |
| Observation well, late time | converges to Theis |
| Kahuda & Pech Eq. 34 on noise-free curves (C_D 10²–10⁵, W 0–50) | recovers W within ±0.3 |

## Publish (shinyapps.io)

1. Create a free account at https://www.shinyapps.io.
2. In RStudio, open `app.R` and click the blue **Publish** icon.
3. Choose ShinyApps.io and include all files: `app.R`, `R/` and `data/`.
