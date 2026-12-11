date := `TZ=Asia/Shanghai date +%F`

default:
    @just --list

today:
    cabal run aya -- --out out/{{date}} run
