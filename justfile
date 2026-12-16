date := `TZ=Asia/Shanghai date +%F`

default:
    @just --list

# 出报，再做视频（新闻简报与深度报告）；视频没做成也照样以成功结束，定时任务仍会打开报纸
today: paper
    -cabal run aya -- video out/{{date}}

# 只出报
paper:
    cabal run aya -- --out out/{{date}} run

# 用当天的一期做视频（经视频框架真真在远程机器上出片）
video:
    cabal run aya -- video out/{{date}}

# 用 Chromium 打开最新一期的报纸（out/<日期>/report.pdf 里日期最新的一期）
latest:
    #!/usr/bin/env bash
    pdf=$(ls -1 out/[0-9][0-9][0-9][0-9]-[0-9][0-9]-[0-9][0-9]/report.pdf 2>/dev/null | sort | tail -n 1)
    if [ -z "$pdf" ]; then echo "还没有生成过报纸" >&2; exit 1; fi
    exec chromium-browser --new-window "file://$(realpath "$pdf")"

# 浏览器经 systemd-run 放进单独的单元，调用它的服务结束时不会被一起清理；
# 它用的是 systemd 用户实例的环境，登录后带着 WAYLAND_DISPLAY 等变量。

# 给定时任务用：等登录了桌面再打开最新一期
open:
    #!/usr/bin/env bash
    until systemctl --user is-active --quiet graphical-session.target \
        && systemctl --user show-environment | grep -qE '^(WAYLAND_DISPLAY|DISPLAY)='; do
        sleep 15
    done
    exec systemd-run --user --collect --quiet --working-directory='{{justfile_directory()}}' '{{just_executable()}}' latest
