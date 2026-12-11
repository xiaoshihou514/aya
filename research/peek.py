#!/usr/bin/env python3
"""查看一个页面：状态、标题、匹配正则的前若干个链接或片段。用法：peek.py 地址 [正则] [数量]"""
import re
import sys

from probe import fetch

url = sys.argv[1]
pattern = sys.argv[2] if len(sys.argv) > 2 else r"""href=["']([^"']+)["']"""
limit = int(sys.argv[3]) if len(sys.argv) > 3 else 12
try:
    code, body = fetch(url)
except Exception as exc:  # noqa: BLE001
    print(f"失败 {exc}")
    sys.exit()
title = re.search(r"<title>([^<]*)", body)
print(f"{code} 长度={len(body)} 标题={title.group(1).strip()[:60] if title else '-'}")
seen = []
for m in re.finditer(pattern, body):
    s = m.group(1) if m.groups() else m.group(0)
    if s not in seen:
        seen.append(s)
    if len(seen) >= limit:
        break
for s in seen:
    print("  ", s[:150])
