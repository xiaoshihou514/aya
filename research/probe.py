#!/usr/bin/env python3
"""探测新闻源：能否访问、条目总数、48 小时内的条目数、最新时间。

用法：probe.py 源列表文件
源列表每行：名称|地址|种类，种类为 rss（默认）或 html:正则（统计页面里匹配正则的当日链接）。
"""
import concurrent.futures as cf
import datetime as dt
import email.utils
import gzip
import re
import sys
import urllib.request
import zlib

UA = "Mozilla/5.0 (X11; Linux x86_64; rv:140.0) Gecko/20100101 Firefox/140.0"
NOW = dt.datetime.now(dt.timezone.utc)
WINDOW = dt.timedelta(hours=48)


def fetch(url):
    req = urllib.request.Request(url, headers={"User-Agent": UA, "Accept-Encoding": "gzip, deflate"})
    with urllib.request.urlopen(req, timeout=20) as resp:
        raw = resp.read()
        enc = resp.headers.get("Content-Encoding", "")
        code = resp.status
    if enc == "gzip" or raw[:2] == b"\x1f\x8b":
        raw = gzip.decompress(raw)
    elif enc == "deflate":
        raw = zlib.decompress(raw)
    for charset in ("utf-8", "gb18030", "euc-kr", "shift_jis", "latin-1"):
        try:
            return code, raw.decode(charset)
        except UnicodeDecodeError:
            continue
    return code, raw.decode("utf-8", "replace")


DATE_TAGS = re.compile(r"<(pubDate|updated|published|dc:date)>\s*(?:<!\[CDATA\[)?([^<\]]+)", re.I)


def parse_date(text):
    text = text.strip()
    try:
        d = email.utils.parsedate_to_datetime(text)
    except (TypeError, ValueError):
        d = None
    if d is None:
        try:
            d = dt.datetime.fromisoformat(text.replace("Z", "+00:00"))
        except ValueError:
            m = re.match(r"(\d{4})-(\d{2})-(\d{2})[ T](\d{2}):(\d{2})", text)
            if not m:
                return None
            d = dt.datetime(*map(int, m.groups()), tzinfo=dt.timezone(dt.timedelta(hours=8)))
    if d.tzinfo is None:
        d = d.replace(tzinfo=dt.timezone.utc)
    return d


def probe_rss(body):
    items = re.split(r"<(?:item|entry)[\s>]", body)[1:]
    dates = []
    for item in items:
        m = DATE_TAGS.search(item)
        if m:
            d = parse_date(m.group(2))
            if d:
                dates.append(d)
    fresh = sum(1 for d in dates if NOW - d <= WINDOW and d - NOW <= dt.timedelta(hours=24))
    newest = max(dates).strftime("%m-%d %H:%M") if dates else "-"
    return len(items), fresh, newest


def probe_html(body, pattern):
    days = {(NOW - dt.timedelta(days=k)).astimezone(dt.timezone(dt.timedelta(hours=9))) for k in (0, 1)}
    links = set(re.findall(pattern, body))
    stamps = set()
    for d in days:
        stamps |= {d.strftime(f) for f in ("%Y%m%d", "%Y-%m/%d", "%Y/%m%d", "%Y-%m-%d", "%Y/%m/%d", "%Y%m/%d")}
    fresh = sum(1 for link in links if any(s in link for s in stamps))
    return len(links), fresh, "-"


def probe(line):
    parts = line.split("|", 2)
    name, url = parts[0], parts[1]
    kind = parts[2] if len(parts) > 2 else "rss"
    try:
        code, body = fetch(url)
    except Exception as exc:  # noqa: BLE001
        return f"{name:22} 失败 {type(exc).__name__}: {str(exc)[:60]}"
    if kind == "html":
        total, fresh, newest = probe_html(body, r"""href=["']([^"']+)["']""")
    elif kind.startswith("html:"):
        total, fresh, newest = probe_html(body, kind[5:])
    else:
        total, fresh, newest = probe_rss(body)
    flag = "✓" if fresh >= 3 else ("△" if total else "✗")
    return f"{flag} {name:22} {code} 条目={total:<4} 48小时内={fresh:<4} 最新={newest}"


def main():
    lines = [l.strip() for l in open(sys.argv[1], encoding="utf-8") if l.strip() and not l.startswith("#")]
    with cf.ThreadPoolExecutor(24) as pool:
        for result in pool.map(probe, lines):
            print(result, flush=True)


if __name__ == "__main__":
    main()
