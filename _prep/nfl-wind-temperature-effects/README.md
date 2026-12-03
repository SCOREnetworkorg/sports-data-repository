# NFL wind and temperature effects: preparation code

Code behind the dataset page `football/nfl-wind-temperature-effects.qmd`.

- `backtest.py` rebuilds the results tables from the public nflverse files (`games.csv` and `stats_player_week_{2014..2025}.csv`). It needs only numpy and pandas and downloads nothing. Usage: `python backtest.py --data DIR --out DIR`.
- The four CSVs in `data/` (`results-wind15.csv`, `results-wind15-19.csv`, `results-temperature.csv`, `games-per-bucket.csv`) are copied unchanged from the source repository. They are the published tables, kept as originally published; `backtest.py` writes full-precision versions.

Source repository (README, the other scripts, full history): <https://github.com/smartprophq/nfl-wind-props-backtest>

Author: Harrison Spielman, SmartProp.net.

Licenses: code MIT; text, tables and CSV results Creative Commons Attribution 4.0 International (CC BY 4.0), credit "Harrison Spielman, SmartProp.net". Underlying data: nflverse, also CC BY 4.0 (<https://nflverse.com/>). Full license text: <https://github.com/smartprophq/nfl-wind-props-backtest/blob/main/LICENSE>
