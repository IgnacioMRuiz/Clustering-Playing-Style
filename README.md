# Who plays like whom

An R model that groups teams by the way they play, whatever their place in the table. In December 2023 I used it on the
Premier League and the Championship and it sorted the teams into five styles.

**Read the study:** https://ignaciomolina.pages.dev/styles

## How it works

1. Nineteen measures describe each team over the season. Most are ratios, so a team that has the ball a lot does not look
   different only because it makes more passes: long passes per pass, progressive passes per pass into the final third, high
   recoveries, passes allowed per defensive action (PPDA).
2. UMAP brings the nineteen measures down to two, so teams that play alike land close together on a map.
3. A Gaussian mixture model draws the groups on that map.

## The scripts

| Script | What it does |
|---|---|
| `1_hyperparameters.R` | Tries 14,350 combinations of UMAP settings and number of groups, and lists the ten that separate the groups best (silhouette). It is slow. |
| `2_clustering.R` | Works out the measures, runs UMAP with its default settings, makes five groups and prints the teams in each. |
| `3_map.R` | Draws the map of teams. Run it after `2_clustering.R`, in the same session. |
| `4_radars.R` | Draws one radar for each group. Also after `2_clustering.R`. |

The comments in the code are in Spanish.

## Data

The study used Wyscout data, which is licensed and is not in this repository. To run the scripts, save a spreadsheet as
`data/team_stats.xlsx` with one row per team and these columns:

`Team`, `Passes`, `Passes accurate`, `Long passes`, `Lateral passes`, `Progressive passes`, `Passes to final third`,
`Deep completed passes`, `Average pass length`, `Average passes per possession`, `Penalty area entries`, `Crosses`,
`Offsides`, `Losses`, `Offensive duels`, `Defensive duels`, `Aerial duels`, `Aerial Duels won`, `Sliding tackles`,
`Interceptions`, `Clearances`, `Fouls`, `Yellow cards`, `Red cards`, `PPDA`, `% Recoveries High`, `Match tempo`

Packages: `readxl`, `dplyr`, `umap`, `mclust`, `ggplot2`, `ggrepel`, `plotly`, `cluster`, `fpc`, `factoextra`, `radarchart`, `fmsb`.
