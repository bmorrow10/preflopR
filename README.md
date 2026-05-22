# PreflopR

An R script that generates Texas Hold'em preflop open-raise range charts for any position and table size (2–9 players).

Each chart is a 13×13 hand matrix showing every possible starting hand combination — suited, offsuit, and pairs — color-coded by whether you should **raise** or **fold** from that position.

## Example Output

> 6-Handed, Button (BTN) — one of the widest ranges

![Example chart](examples/preflopR_6p_BTN.png)

## Requirements

```r
install.packages(c("ggplot2", "tidyverse"))
```

## Usage

```r
source("preflopR.R")

# View a chart interactively in RStudio
show_range_chart(n_players = 6, position = "BTN")
show_range_chart(n_players = 9, position = "UTG")
show_range_chart(n_players = 2, position = "BTN")

# Save a single chart as PNG
save_range_chart(n_players = 9, position = "CO", filename = "9p_CO.png")

# Save all positions for a table size
save_all_positions(n_players = 9, dir = "charts/9handed")
save_all_positions(n_players = 6, dir = "charts/6max")

# Save charts for every table size
for (n in 2:9) save_all_positions(n, dir = sprintf("charts/%dp", n))
```

## Positions by Table Size

| Players | Positions |
|---------|-----------|
| 2 | BTN, BB |
| 3 | BTN, SB, BB |
| 4 | BTN, CO, SB, BB |
| 5 | BTN, CO, HJ, SB, BB |
| 6 | BTN, CO, HJ, UTG, SB, BB |
| 7 | BTN, CO, HJ, MP, UTG, SB, BB |
| 8 | BTN, CO, HJ, MP, UTG+1, UTG, SB, BB |
| 9 | BTN, CO, HJ, MP, UTG+2, UTG+1, UTG, SB, BB |

## How to Read the Chart

- **Upper-left triangle** — Suited hands (e.g. A♠K♠ = AKs)
- **Lower-right triangle** — Offsuit hands (e.g. A♠K♥ = AKo)
- **Diagonal** — Pocket pairs (AA, KK, QQ...)
- **Green** — Raise
- **Dark** — Fold

## Range Philosophy

Ranges are GTO-approximate open-raise guidelines:
- Tighten significantly from early position (UTG) due to more players left to act
- Loosen from late position (BTN, CO) where you have positional advantage
- Heads-up (2-player) uses the widest ranges since you are never out of position relative to the whole table
- Suited hands are played wider than offsuit equivalents due to flush equity
- 3–5 and 7–8 player tables inherit the nearest matching range (6-max or full ring)

These ranges are a solid starting point but are not solver-derived. For exact GTO ranges consider tools like PioSOLVER or GTO Wizard.

## License

MIT
