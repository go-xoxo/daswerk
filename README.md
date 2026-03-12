# xoxo-go/daswerk

Public Haskell-first slice of the local `openclaw` world.
This repo is the smaller live-facing sibling of `go-xoxo/openclaw`.

## Included

- `hasel2/livecalc/`: tiny cabal app for deep `x/y` / prime / arm-length calculations
- `hasel2/artifacts/live_mix_report.md`: report generated through real Haskell REPL paths
- `xoxo-go/daswerk.md`: the text layer
- `core/*.hs`: the main standalone Haskell tools

## Verified paths

The livecalc project was executed through:

- `runghc -isrc .\app\Main.hs`
- `ghci -isrc .\app\Main.hs -e main`
- `cabal repl exe:livecalc --repl-options=-e --repl-options=main`

## Notes

- public code only
- no secrets intended
- no external account setup was performed
