
# Modeling Corner Kick Strategies: An xG Approach Combined with Monte Carlo Simulation

Course project STAN48 – Programming for Data Science, Lund University, 2026.

This project builds a logistic regression model that estimates the probability
that a corner kick ends in a goal (Expected Goals from Corner, xGc). The model is
then used in a Monte Carlo simulation to compare five corner-kick strategies.

## Contents

- `Project_code.R`: data collection, preprocessing, modelling, and simulation
- `README.md`: this file

## Data

The event data comes from StatsBomb's free open data, accessed through the
[StatsBombR](https://github.com/hudl/StatsBombR) R package. The data covers
218 matches from four international tournaments:

- UEFA European Championship 2021
- FIFA World Cup 2022
- Africa Cup of Nations 2023
- UEFA European Championship 2024

The raw data is not included in this repository. Use of StatsBomb's open data is
subject to [StatsBomb's terms of use](https://github.com/statsbomb/open-data). To reproduce the
analysis, install StatsBombR and fetch the data as described in the script.

## Method

1. **Filtering:** Keep events with `play_pattern.name == "From Corner"`. Each corner
   starts an event chain that ends with a clearance, an interception, or a shot.
2. **Outcome:** The target `is.goal` is 1 if any event in the corner's event chain is a goal, else 0.
3. **Harmonization:** Corners taken from either touchline are mirrored to one side
   so that the coordinates are comparable.
4. **Features:**
   - Opening angle to goal, computed from the vectors to each goalpost
   - End location (y-direction)
   - Inswinging and outswinging dummies
   - Incomplete (whether the corner reached a teammate)
5. **Model:** Logistic regression with a fixed set of predictors (see the script).
6. **Simulation:** For each of five strategies, bootstrap 1,000 delivery points from
   the matching region, assign curvature and completion, and draw goal outcomes
   from the model. Repeat 100 times and report goals per 100 corners with Monte
   Carlo standard errors.

## How to run

1. Install R and the packages StatsBombR, tidyverse, ggsoccer, latex2exp, corrplot, patchwork.
2. Run Project_code.R from top to bottom. It fetches the data and saves intermediate results.

## Results in brief

- The model fits the data well (deviance 559.6 against a null deviance of 586.7).
  The opening angle and whether the corner reached a teammate are the strongest predictors.
- Outswinging strategies had higher mean goals per 100 corners than the inswinging
  equivalents. The best strategy was a central penalty-box outswing (3.99), followed by
  far-post outswing (3.94). The inswing strategies were 3.41 (near post) and 3.36 (far post).

## Limitations

- The model is trained and evaluated on the same data. There is no external test set.
- The outswing advantage may come partly from the assumed delivery rates, not only
  from curvature.
- The data is observational and comes from international tournaments only.
- The model is fitted on all available data and has not been evaluated on unseen data.

## Author

Eskil Carlström. Written as a course project.

