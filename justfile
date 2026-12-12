date := `TZ=Asia/Shanghai date +%F`

default:
    @just --list

today:
    cabal run aya -- --out out/{{date}} run

# 用 Chromium 打开最新一期的报纸（out/<日期>/report.pdf 里日期最新的一期）
latest:
    #!/usr/bin/env bash
    pdf=$(ls -1 out/[0-9][0-9][0-9][0-9]-[0-9][0-9]-[0-9][0-9]/report.pdf 2>/dev/null | sort | tail -n 1)
    if [ -z "$pdf" ]; then echo "还没有生成过报纸" >&2; exit 1; fi
    exec chromium-browser --new-window "file://$(realpath "$pdf")"
