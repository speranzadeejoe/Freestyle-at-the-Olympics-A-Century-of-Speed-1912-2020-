# Freestyle at the Olympics: A Century of Speed (1912–2020)

An interactive data story about how Olympic freestyle swimming has changed over more than a hundred years: how much faster swimmers have become, how sprint and distance events differ, which nations have dominated, how the gap between men and women has narrowed, and how participation has spread around the world.

## Contents

| File | Description |
|------|-------------|
| `data_story_4B.qmd` | Quarto source for the data story |
| `A1982940_data_story_4B.html` | Rendered, self-contained data story (open in any browser) |
| `A1982940_shiny_app.R` | Interactive Shiny app version of the story |
| `olympic_swimming.csv` | Olympic swimming results dataset (1912–2020) |
| `A1982940_documentation_construction_design.pdf` | Documentation of construction and design choices |
| `A1982940_log_feedback_ai_use.pdf` | Development log, feedback received and AI-use statement |

## The Story in Six Figures

1. **Overall improvement** – Gold-medal times shown as % faster than the earliest result, by gender, with an event filter.
2. **Sprint vs Distance** – Finishing times by gender for sprint (50–200m) and distance (400m+) events.
3. **National dominance** – Which countries have won the most freestyle medals.
4. **Gender gap** – How the difference between men's and women's times has changed.
5. **Event improvement** – Improvement over time for each freestyle distance.
6. **Global participation** – How many nations take part and win medals across the decades.

## Data

`olympic_swimming.csv` holds about 4,360 Olympic swimming results with columns: `Location`, `Year`, `Distance (in meters)`, `Stroke`, `Relay?`, `Gender`, `Team`, `Athlete`, `Results`, `Rank`.

Processing steps:
- Keep only **Freestyle** events.
- Convert result times (`ss.ss`, `m:ss.ss`, `h:mm:ss`) to seconds; non-time entries (e.g. DNS/DSQ) become missing.
- Analyse **individual** events only (relays excluded) and group distances into Sprint (≤200m) and Distance (400m+).

## Requirements

R (4.x) with these packages:

```r
install.packages(c("shiny", "bslib", "plotly", "ggplot2", "dplyr",
                   "stringr", "forcats", "scales"))
```

Rendering the story also needs [Quarto](https://quarto.org).

## How to Run

Keep `olympic_swimming.csv` in the same folder as the scripts (or edit `data_path` at the top of each file).

**View the data story:** open `A1982940_data_story_4B.html` in a browser, or re-render it:

```bash
quarto render data_story_4B.qmd
```

**Launch the Shiny app:**

```r
shiny::runApp("A1982940_shiny_app.R")
```

The app has one tab per figure, each with filters (event, gender, decade) to explore the data.

## Author

Speranza Deejoe
