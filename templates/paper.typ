// 《東亞視界》的版式。数据来自同目录的 paper.json，由 aya 生成。
// 稿件文字一律以字符串形式放进版面，不当作 Typst 标记解析。
// 版面分三种：新闻版（kind 为 news）、评论版（kind 为 opinion）与深度报道版（kind 为 feature）。
//
// 可读性的取舍：内页三栏、行距放宽；每一版在 10.5 到 8.6 磅之间取排得进一页的最大正文字号，
// 8.6 磅、只留头条配图仍排不下时，从最后一篇起把消息改作简讯（栏内至少留两篇）。字号到上限仍有空余时，从本版的候补简讯里补进简讯栏；
// 候补用完仍有空余时，正文再放大到 12 磅以内。
// 标题字号随正文按比例缩放。

#let data = json("paper.json")

// 模板目录里的图片（报头的图标）不复制进出版目录。aya 排版时用 --input assets=… 给出模板目录
// （以 --root 为根的绝对路径）；直接在 out/<日期>/ 里编译时按默认的相对位置找，
// 要加 --root ../..，Typst 才读得到出版目录之外的文件。
#let assets = sys.inputs.at("assets", default: "../../templates")
#let icon = assets + "/icon.png"

// Typst 0.14 不支持可变字体，这里只用静态字体：思源宋体 CN（Typst 里叫 Source Han Serif）
// 作正文与标题，微软雅黑作版名、栏名等标签，霞鹜文楷作评论；思源等宽 K 兜底韩文。
#let serif = ("Source Han Serif", "Source Han Mono K")
#let sans = ("Microsoft YaHei", "Source Han Mono K")
#let kai = ("LXGW WenKai", "Source Han Serif")

#let ink = rgb("#1a1a1a")
#let muted = rgb("#5a5a5a")
#let red = rgb("#a3141c")
#let tint = rgb("#f6f1e6")
#let hairline = 0.35pt + rgb("#c4c4c4")
#let gutter = 6mm
// 正文字号的候选，从大到小。每一版取排得进一页的最大字号，版面不留大片空白。
#let body-sizes = range(0, 39).map(i => 10.5pt - i * 0.05pt)

#let opt(record, key) = record.at(key, default: none)

#set document(title: data.masthead + " " + data.date_text, author: data.editor)
#set text(font: serif, size: body-sizes.first(), lang: "zh", region: "cn", fill: ink)
#set par(justify: true, leading: 0.82em, spacing: 0.82em, first-line-indent: (amount: 2em, all: true))
#show link: set text(fill: ink)

// 栏名、版名等标签。
#let label-text(name, size: 11pt) = text(font: sans, weight: "bold", size: size, fill: red, name)

// 版眉：第一版是报头，其余各版写版次、版名、报名与日期；续页在版名后加“（续）”。
#let header = context {
  let current = here().page()
  let marks = query(<board>).filter(m => m.location().page() <= current)
  if current > 1 and marks.len() > 0 {
    let mark = marks.last()
    let continued = mark.location().page() < current
    set par(first-line-indent: 0pt)
    grid(
      columns: (1fr, auto, 1fr),
      align: (left + bottom, center + bottom, right + bottom),
      text(font: sans, size: 8.5pt, fill: muted, "第" + str(mark.value.number) + "版"),
      label-text(mark.value.board + (if continued { "（续）" } else { "" }), size: 12.5pt),
      text(font: sans, size: 8.5pt, fill: muted, data.masthead + "　" + data.date_text),
    )
    v(-3pt)
    line(length: 100%, stroke: 1.2pt + red)
  }
}

#let footer = context {
  set par(first-line-indent: 0pt)
  align(center, text(font: sans, size: 8pt, fill: muted, "— " + str(here().page()) + " —"))
}

#set page(paper: "a3", margin: (x: 15mm, top: 21mm, bottom: 15mm), header: header, footer: footer, header-ascent: 28%)

// 报头。
#let masthead = {
  set par(first-line-indent: 0pt, justify: false)
  grid(
    columns: (auto, 1fr, auto),
    column-gutter: 5mm,
    align: (left + horizon, left + horizon, right + bottom),
    image(icon, height: 34mm),
    text(font: serif, weight: 900, size: 86pt, fill: red, tracking: 0.06em, data.masthead),
    {
      set text(font: sans, size: 9pt, fill: muted)
      set par(leading: 0.45em, spacing: 0.45em)
      set align(right)
      par(text(size: 13pt, weight: "bold", fill: ink, data.date_text))
      par("今日 " + str(data.pages.len()) + " 版　主编 " + data.editor)
      par(data.subtitle)
    },
  )
  v(2pt)
  line(length: 100%, stroke: 2.4pt + red)
  v(-7pt)
  line(length: 100%, stroke: 0.6pt + red)
  v(4pt)
}

// 标题：引题、主题、副题。行框按字体的上伸、下伸部计算，三行不会相互压叠。
#let head(s, size, centered: false) = {
  set text(top-edge: "ascender", bottom-edge: "descender")
  set par(first-line-indent: 0pt, justify: false, leading: 0.22em, spacing: 0.3em)
  set align(if centered { center } else { left })
  let kicker = opt(s, "kicker")
  let sub = opt(s, "subheadline")
  if kicker != none { par(text(weight: "medium", size: calc.max(size * 0.46, 0.95em), fill: muted, kicker)) }
  par(text(weight: 900, size: size, s.headline))
  if sub != none { par(text(weight: "bold", size: calc.max(size * 0.5, 1.05em), sub)) }
}

// 来源：只有一家媒体时列出媒体名；几家媒体时列出各家的说法。媒体名链接到原文。
#let source-notes(s) = {
  let sources = s.sources
  if sources.len() > 0 {
    set par(first-line-indent: 0pt, justify: false, leading: 0.55em, spacing: 0.4em)
    set text(size: 0.82em, fill: muted)
    block(above: 0.75em, {
      let noted = sources.filter(x => x.note != "")
      if sources.len() > 1 and noted.len() > 1 {
        // 最多列六家的说法，其余只列媒体名，免得来源喧宾夺主。
        let shown = noted.slice(0, calc.min(6, noted.len()))
        let others = sources.filter(x => not shown.contains(x))
        par(text(weight: "bold", fill: red, "各方说法"))
        for x in shown {
          par({
            link(x.url, text(weight: "bold", fill: ink, x.media))
            "　"
            x.note
          })
        }
        if others.len() > 0 {
          par({
            "另有"
            others.map(x => link(x.url, x.media)).join("、")
            "报道。"
          })
        }
      } else {
        par({
          text(weight: "bold", "来源　")
          sources.map(x => link(x.url, x.media)).join("　")
        })
      }
    })
  }
}

// 编者按：浅底、左侧红线，楷体。
#let editor-note(note) = block(width: 100%, fill: tint, inset: (x: 6pt, y: 5pt), stroke: (left: 2pt + red), below: 0.7em, {
  set par(first-line-indent: 0pt)
  set text(font: kai)
  text(font: sans, weight: "bold", fill: red, size: 0.9em, "编者按")
  h(0.5em)
  note
})

// 编者按、电头、导语、主体、背景、来源。
#let story-text(s) = {
  let note = opt(s, "editor_note")
  if note != none { editor-note(note) }
  par({
    text(weight: "bold", "本报" + s.dateline + "综合电")
    h(0.5em)
    s.lead
  })
  for p in s.body { par(p) }
  let background = opt(s, "background")
  if background != none { par(background) }
  source-notes(s)
}

// 配图：按给定高度裁切（cover），下方注明来源。
#let figure-block(img, h) = block(width: 100%, below: 0.6em, {
  block(width: 100%, height: h, clip: true, image(img.file, width: 100%, height: h, fit: "cover"))
  v(-0.45em)
  align(right, text(font: sans, size: 0.68em, fill: muted, "图：" + img.credit))
})

// 栏内的一篇消息。有配图时，图放在标题之下、电头之前，高度由排版决定。
#let story(s, size: 1.6em, img-h: none) = block(width: 100%, breakable: true, {
  head(s, size)
  v(0.5em)
  let img = opt(s, "image")
  if img != none and img-h != none { figure-block(img, img-h) }
  story-text(s)
})

// 平衡分栏：先量出正文在单栏里的高度，再把分栏块的高度定为它的 1/n，文字就会均匀地流进各栏。
#let balanced-columns(n, body) = layout(size => {
  let width = (size.width - (n - 1) * gutter) / n
  let height = measure(block(width: width, body)).height
  block(width: 100%, height: height / n + 2.4em, columns(n, gutter: gutter, body))
})

// 版面头条：标题通栏居中；有配图时正文两栏、图占第三栏且与正文等高，没有配图时正文三栏。
#let lead-story(s, size, show-image: true) = {
  v(6pt)
  head(s, size, centered: true)
  v(8pt)
  let img = if show-image { opt(s, "image") } else { none }
  if img == none {
    balanced-columns(3, story-text(s))
  } else {
    layout(region => {
      let text-width = (region.width - gutter) * 2 / 3
      let image-width = (region.width - gutter) / 3
      let body = balanced-columns(2, story-text(s))
      let text-height = measure(block(width: text-width, body)).height
      let natural = image-width * img.height / img.width
      context {
        let caption = 1.2em.to-absolute()
        let h = calc.max(calc.min(text-height - caption, image-width * 1.3), calc.min(natural, image-width * 0.6))
        grid(columns: (2fr, 1fr), column-gutter: gutter, body, figure-block(img, h))
      }
    })
  }
  v(2pt)
  line(length: 100%, stroke: 0.8pt + ink)
  v(8pt)
}

#let brief(b) = par({
  text(weight: "bold", b.headline)
  h(0.6em)
  b.lead
  if b.sources.len() > 0 {
    // 来源最多列三家：由消息改作简讯的稿件可能有十来家来源，全列出来比正文还长。
    let names = b.sources.map(x => x.media)
    let listed = if names.len() > 3 { names.slice(0, 3).join("、") + "等 " + str(names.len()) + " 家" } else { names.join("、") }
    h(0.4em)
    text(size: 0.8em, fill: muted, "（" + listed + "）")
  }
})

#let briefs-block(items, n) = {
  if items.len() > 0 {
    block(width: 100%, above: 1.4em, {
      line(length: 100%, stroke: 1.2pt + red)
      v(4pt)
      label-text("简讯")
      v(6pt)
      set par(first-line-indent: 0pt, spacing: 0.9em)
      balanced-columns(n, for b in items { brief(b) })
    })
  }
}

#let index-box = block(width: 100%, {
  set par(first-line-indent: 0pt, justify: false, leading: 0.5em, spacing: 0.5em)
  label-text("今日导读", size: 12pt)
  v(2pt)
  line(length: 100%, stroke: 0.8pt + ink)
  for p in data.pages.slice(1) {
    v(5pt)
    par(text(font: sans, weight: "bold", size: 9.5pt, fill: red, "第" + str(p.number) + "版　" + p.board))
    if p.kind == "feature" {
      par(text(size: 9.5pt, p.feature.headline))
    } else if p.kind == "opinion" {
      for o in p.opinions.slice(0, calc.min(3, p.opinions.len())) {
        par(text(size: 9.5pt, o.title))
      }
    } else {
      for s in p.stories.slice(0, calc.min(3, p.stories.len())) {
        par(text(size: 9.5pt, s.headline))
      }
    }
  }
})

// 头版底部的本报评论：通栏，栏目名与标题在上，正文平衡地分成三栏，末尾署名；主编署名的配头像。
// 只在没有评论版时用（没有短评、评论只有一篇时不单独设版）。
#let commentary-box(o) = block(width: 100%, breakable: true, fill: tint, inset: (x: 12pt, y: 10pt), above: 1.4em, stroke: (top: 2pt + red), {
  set par(first-line-indent: 0pt)
  label-text(o.column, size: 1.2em)
  v(4pt)
  par(justify: false, text(weight: 900, size: 2em, o.title))
  v(6pt)
  set text(font: kai, size: 1.05em)
  set par(leading: 0.85em, spacing: 0.85em, first-line-indent: (amount: 2em, all: true), justify: true)
  balanced-columns(3, {
    for p in o.paragraphs { par(p) }
    align(right, if o.byline == data.editor {
      grid(columns: 2, column-gutter: 2mm, align: horizon, text(weight: "bold", o.byline), image(icon, height: 10mm))
    } else {
      text(weight: "bold", o.byline)
    })
  })
})

#let colophon = block(width: 100%, above: 1.6em, {
  line(length: 100%, stroke: hairline)
  v(3pt)
  set text(font: sans, size: 7.5pt, fill: muted)
  set par(first-line-indent: 0pt, justify: false, leading: 0.5em, spacing: 0.4em)
  par(text(weight: "bold", "本期说明"))
  for entry in data.colophon { par(entry) }
})

// ---------------------------------------------------------------------------
// 动态排版
//
// 栏内的稿件有两种排法：
//
// · 整篇排（首选）：一篇稿件整篇放在一栏里。先按配图的基本高度量出每篇稿件的实际高度，
//   按高度把稿件分到各栏。
// · 接排：整篇排不下、或要拿掉过半的配图才排得下时，改成报纸常见的接排——稿件按先后一篇接一篇
//   地流过各栏，一栏排不完的在下一栏接着排。稿件拆成“单元”（开头、主体各段、来源），单元不拆开。
//   整篇排时一栏只能放整数篇，四篇长稿分到三栏必有一栏放两篇，栏高由它决定，另外两栏大片留白；
//   接排没有这个问题。
//
// 两种排法都把各栏撑到同一个目标高度：栏内剩余的空间先分给配图加高（裁切比例变化），
// 还剩下的分到稿件之间的间隔里。这样三栏底部齐平，版面不留大片空白。
// ---------------------------------------------------------------------------

#let divider-gap = 0.9em

// 在指定正文字号下的内容。测量必须把字号写在被测内容里面。
#let at-size(size, body) = { set text(size: size); body }

// 栏内的一项内容：height 是实际高度（磅），grow 是可加高的余量（磅），make 按加高量生成内容。
// sep 是它不在栏顶时与上一项之间的间隔："story" 表示稿件之间的分隔线，数字表示同一篇稿件里
// 相邻单元的间距（磅）。
#let story-entry(s, head-size, width, size, ratio) = {
  let img = opt(s, "image")
  if img == none or ratio == 0 {
    let body = at-size(size, story(s, size: head-size))
    (height: measure(block(width: width, body)).height / 1pt, grow: 0, make: _ => body, sep: "story")
  } else {
    let natural = width * img.height / img.width
    let base = calc.min(natural, width * ratio)
    let ceiling = width * 0.9
    (
      height: measure(block(width: width, at-size(size, story(s, size: head-size, img-h: base)))).height / 1pt,
      grow: calc.max(0pt, ceiling - base) / 1pt,
      make: add => at-size(size, story(s, size: head-size, img-h: base + add * 1pt)),
      sep: "story",
    )
  }
}

#let fixed-entry(body, width, size) = {
  let sized = at-size(size, body)
  (height: measure(block(width: width, sized)).height / 1pt, grow: 0, make: _ => sized, sep: "story")
}

// 接排用的单元：开头（标题、配图、编者按、电头与导语）是一个单元，主体各段、背景、来源各一个。
// 每个单元包成不可拆、上下间距为零的块，单元之间的间距由排版显式给出，栏高才能准确地加出来。
// gap 是与上一单元的间距，以字号为单位；开头没有（它的上面是稿件之间的分隔线）。
#let unit-block(body) = block(width: 100%, above: 0pt, below: 0pt, breakable: false, body)

#let story-units(s, head-size) = {
  let units = ((
    gap: none,
    make: img-h => unit-block({
      head(s, head-size)
      v(0.5em)
      let img = opt(s, "image")
      if img != none and img-h != none { figure-block(img, img-h) }
      let note = opt(s, "editor_note")
      if note != none { editor-note(note) }
      par({
        text(weight: "bold", "本报" + s.dateline + "综合电")
        h(0.5em)
        s.lead
      })
    }),
  ),)
  let background = opt(s, "background")
  for p in s.body + (if background != none { (background,) } else { () }) {
    units.push((gap: 0.82, make: _ => unit-block(par(p))))
  }
  if s.sources.len() > 0 { units.push((gap: 0.75, make: _ => unit-block(source-notes(s)))) }
  units
}

// 一栏的内容。stretch 为真时间隔可以拉伸：稿件之间的分隔线两侧拉得多，同一篇里的段距只拉一点。
#let column-body(col, share, stretch) = {
  for (i, e) in col.enumerate() {
    if i > 0 {
      if e.sep == "story" {
        v(divider-gap)
        if stretch { v(1fr) }
        line(length: 100%, stroke: hairline)
        if stretch { v(1fr) }
        v(divider-gap)
      } else {
        v(e.sep * 1pt)
        if stretch { v(0.12fr) }
      }
    }
    (e.make)(calc.min(e.grow, share))
  }
}

// 一种分栏方案下各栏的高度与可伸缩余量。预置项（头版导读）固定在最后一栏的顶端。
#let column-stats(assign, entries, n, gap, seed) = {
  let heights = range(n).map(_ => 0)
  let grows = range(n).map(_ => 0)
  let counts = range(n).map(_ => 0)
  if seed != none {
    heights.at(n - 1) += seed.height
    counts.at(n - 1) += 1
  }
  for (i, e) in entries.enumerate() {
    let c = assign.at(i)
    if counts.at(c) > 0 { heights.at(c) += gap }
    heights.at(c) += e.height
    grows.at(c) += e.grow
    counts.at(c) += 1
  }
  (heights: heights, grows: grows)
}

// 方案的代价：超出目标高度的部分重罚；其余是各栏连配图加高也填不满的空余之和。
#let layout-cost(stats, target) = {
  let cost = 0
  for (h, g) in stats.heights.zip(stats.grows) {
    if h > target { cost += 1000 * (h - target) } else { cost += calc.max(0, target - h - g) }
  }
  cost + 0.001 * calc.max(..stats.heights)
}

// 整篇排的分栏：先按高度贪心放进最短的一栏，再反复尝试移动一篇或交换两篇，直到代价不再下降。
// 栏内保持原来的先后顺序。
#let arrange(entries, n, gap, target, seed: none) = {
  let k = entries.len()
  let assign = ()
  let heights = range(n).map(_ => 0)
  if seed != none { heights.at(n - 1) += seed.height }
  for e in entries {
    let shortest = 0
    for i in range(n) { if heights.at(i) < heights.at(shortest) { shortest = i } }
    assign.push(shortest)
    heights.at(shortest) += e.height + gap
  }
  let cost-of(a) = layout-cost(column-stats(a, entries, n, gap, seed), target)
  let best = cost-of(assign)
  let rounds = 0
  let improved = true
  while improved and rounds < 20 {
    improved = false
    rounds += 1
    for i in range(k) {
      for c in range(n) {
        if c != assign.at(i) {
          let candidate = assign
          candidate.at(i) = c
          let cost = cost-of(candidate)
          if cost < best - 0.01 { assign = candidate; best = cost; improved = true }
        }
      }
    }
    for i in range(k) {
      for j in range(i + 1, k) {
        if assign.at(i) != assign.at(j) {
          let candidate = assign
          candidate.at(i) = assign.at(j)
          candidate.at(j) = assign.at(i)
          let cost = cost-of(candidate)
          if cost < best - 0.01 { assign = candidate; best = cost; improved = true }
        }
      }
    }
  }
  let cols = range(n).map(c => {
    let items = if seed != none and c == n - 1 { (seed,) } else { () }
    items + entries.enumerate().filter(((i, _)) => assign.at(i) == c).map(((_, e)) => e)
  })
  let stats = column-stats(assign, entries, n, gap, seed)
  (cols: cols, heights: stats.heights)
}

// 分隔线连同两侧间隔的高度（磅）。
#let divider-height(width, size) = measure(block(width: width, at-size(size, {
  v(divider-gap)
  line(length: 100%, stroke: hairline)
  v(divider-gap)
}))).height / 1pt

// 整篇排的计划：栏宽 = 版宽 / 栏数 − 栏间距。
#let plan-columns(parts, n, region-width, size, ratio, keep, target) = {
  let width = region-width / n - gutter
  let gap = divider-height(width, size)
  let seed = if parts.seed == none { none } else { fixed-entry(parts.seed, width, size) }
  let entries = parts.stories.enumerate().map(((i, s)) => story-entry(s, parts.head-size, width, size, if i < keep { ratio } else { 0 }))
  let plan = arrange(entries, n, gap, target, seed: seed)
  (cols: plan.cols, heights: plan.heights, natural: calc.max(0, ..plan.heights))
}

// 接排时在栏高 cap 之内把各项依次排进各栏：一栏放不下就换到下一栏；栏数不够时返回 none。
// starts 是各栏已经占用的高度（最后一栏顶端的导读）。
#let fill-columns(entries, n, gap, cap, starts) = {
  let cols = range(n).map(_ => ())
  let heights = starts
  let c = 0
  for e in entries {
    let placed = false
    while not placed {
      let empty = cols.at(c).len() == 0
      let before = if empty { if heights.at(c) > 0 { gap } else { 0 } } else if e.sep == "story" { gap } else { e.sep }
      if heights.at(c) + before + e.height <= cap {
        cols.at(c).push(e)
        heights.at(c) += before + e.height
        placed = true
      } else if c < n - 1 {
        c += 1
      } else {
        return none
      }
    }
  }
  cols
}

// 接排的计划：各项依次流过各栏，取排得下的最小栏高，三栏就大致一样高。
#let plan-flow(parts, n, region-width, size, ratio, keep) = {
  let width = region-width / n - gutter
  let height-of(body) = measure(block(width: width, body)).height / 1pt
  let gap = divider-height(width, size)
  let em = size / 1pt
  let seed = if parts.seed == none { none } else { fixed-entry(parts.seed, width, size) }
  let entries = ()
  for (i, s) in parts.stories.enumerate() {
    let img = opt(s, "image")
    let r = if i < keep { ratio } else { 0 }
    let base = if img == none or r == 0 { none } else { calc.min(width * img.height / img.width, width * r) }
    for u in story-units(s, parts.head-size) {
      if u.gap == none {
        entries.push((
          height: height-of(at-size(size, (u.make)(base))),
          grow: if base == none { 0 } else { calc.max(0pt, width * 0.9 - base) / 1pt },
          make: add => at-size(size, (u.make)(if base == none { none } else { base + add * 1pt })),
          sep: "story",
        ))
      } else {
        let body = at-size(size, (u.make)(none))
        entries.push((height: height-of(body), grow: 0, make: _ => body, sep: u.gap * em))
      }
    }
  }
  let starts = range(n).map(c => if seed != none and c == n - 1 { seed.height } else { 0 })
  // 二分找排得下的最小栏高：下界是放不下的，上界是全部排进一栏的高度。
  let low = 0
  let high = calc.max(..starts) + entries.map(e => e.height + gap).sum(default: 0) + 1
  while high - low > 1 {
    let mid = (low + high) / 2
    if fill-columns(entries, n, gap, mid, starts) == none { low = mid } else { high = mid }
  }
  let filled = fill-columns(entries, n, gap, high, starts)
  // 导读排在最后一栏的顶端；它下面的第一项与它之间画分隔线。
  let cols = filled.enumerate().map(((c, col)) => {
    if seed != none and c == n - 1 and col.len() > 0 {
      let first = col.first()
      first.sep = "story"
      (seed, first) + col.slice(1)
    } else if seed != none and c == n - 1 {
      (seed,)
    } else { col }
  })
  // 各栏的高度按排出来的内容实测，不靠估算。
  let heights = cols.map(col => if col.len() == 0 { 0 } else { height-of(at-size(size, column-body(col, 0, false))) })
  (cols: cols, heights: heights, natural: calc.max(0, ..heights))
}

// 按目标高度排出各栏：先加高配图，余下的分到间隔里。
#let render-columns(plan, target, size) = {
  let cells = plan.cols.zip(plan.heights).map(((col, height)) => {
    let spare = calc.max(0, target - height)
    let growable = col.filter(e => e.grow > 0)
    let share = if growable.len() > 0 { spare / growable.len() } else { 0 }
    block(height: target * 1pt, width: 100%, at-size(size, column-body(col, share, true)))
  })
  grid(
    columns: (1fr,) * cells.len(),
    column-gutter: 0pt,
    inset: (x: gutter / 2, y: 0pt),
    stroke: (x, _) => if x > 0 { (left: hairline) } else { none },
    ..cells,
  )
}

// 一版的组成：栏上方（报头、版面头条）、栏内稿件、栏下方（简讯、本期说明）。
// 评论另有一版；没有评论版时，本报评论排在头版底部。
#let page-parts(p, extra, lead-image: true) = {
  let stories = p.stories
  let rest = stories.slice(calc.min(1, stories.len()))
  if p.number == 1 {
    (
      top: { masthead; if stories.len() > 0 { lead-story(stories.first(), 3.4em, show-image: lead-image) } },
      stories: rest,
      head-size: 1.7em,
      seed: if p.at("index", default: true) { index-box } else { none },
      bottom: block(width: 100%, inset: (top: 1em), {
        if not data.pages.any(q => q.kind == "opinion") {
          for o in data.opinions.slice(0, calc.min(1, data.opinions.len())) { commentary-box(o) }
        }
        briefs-block(p.briefs + extra, 3)
      }),
    )
  } else {
    (
      top: { if stories.len() > 0 { lead-story(stories.first(), 2.6em, show-image: lead-image) } },
      stories: rest,
      head-size: 1.6em,
      seed: none,
      bottom: block(width: 100%, inset: (top: 1em), {
        briefs-block(p.briefs + extra, 3)
        if p.number == data.pages.len() { colophon }
      }),
    )
  }
}

// 二分查找：候选从大到小排列，条件对较小的值成立；返回满足条件的最大候选。
#let largest-fitting(candidates, fits) = {
  if candidates.len() == 0 { return none }
  if fits(candidates.first()) { return candidates.first() }
  if not fits(candidates.last()) { return none }
  let lo = 0
  let hi = candidates.len() - 1
  while hi - lo > 1 {
    let mid = calc.quo(lo + hi, 2)
    if fits(candidates.at(mid)) { hi = mid } else { lo = mid }
  }
  candidates.at(hi)
}

// 把最后 k 篇消息改作简讯（只排标题与导语）。
#let demote(p, k) = {
  if k == 0 { return p }
  let n = p.stories.len()
  let q = p
  q.stories = p.stories.slice(0, n - k)
  q.briefs = p.stories.slice(n - k) + p.briefs
  q
}

#let render-page(page) = {
  [#metadata((board: page.board, number: page.number)) <board>]
  layout(region => {
    let limit = region.height / 1pt - 2
    let smallest = body-sizes.last()
    // 在给定的版面内容、字号、补入的简讯与排法下，量出栏上方、栏下方与各栏的高度。
    // config：ratio 是栏内配图的基本高度（栏宽的倍数），前 keep 篇留配图，lead 是版面头条留不留配图，
    // flow 为真时接排。
    let measure-page(p, size, extra, config) = {
      let parts = page-parts(p, extra, lead-image: config.lead)
      let top = measure(block(width: region.width, at-size(size, parts.top))).height / 1pt
      let bottom = measure(block(width: region.width, at-size(size, parts.bottom))).height / 1pt
      let plan = if config.flow {
        plan-flow(parts, 3, region.width, size, config.ratio, config.keep)
      } else {
        plan-columns(parts, 3, region.width, size, config.ratio, config.keep, limit - top - bottom)
      }
      (parts: parts, top: top, bottom: bottom, plan: plan, total: top + bottom + plan.natural)
    }
    let variant(k, index) = { let q = demote(page, k); q.insert("index", index); q }
    // 配图的退让顺序：先依次缩小栏内配图（0.62、0.5、0.4 倍栏宽），再从最次要的稿件起逐篇拿掉，
    // 最后拿掉版面头条的配图。
    let configs-of(p, flow) = {
      let n = p.stories.len()
      (
        (0.62, 0.5, 0.4).map(r => (ratio: r, keep: n, lead: true, flow: flow))
          + range(n - 1, -1, step: -1).map(k => (ratio: 0.4, keep: k, lead: true, flow: flow))
          + ((ratio: 0, keep: 0, lead: false, flow: flow),)
      )
    }
    // 取第一个能让正文排到 9.4 磅以上的配图方案；版面头条的配图比字号重要：9.4 磅排不下时，
    // 允许正文降到最小字号以保住它。都不行时返回 none。
    let pick(p, flow) = {
      let configs = configs-of(p, flow)
      let config = configs.find(c => measure-page(p, 9.4pt, (), c).total <= limit)
      if config == none or not config.lead {
        let keeping = configs.filter(c => c.lead).find(c => measure-page(p, smallest, (), c).total <= limit)
        if keeping != none { config = keeping }
      }
      if config == none and measure-page(p, smallest, (), configs.last()).total <= limit { config = configs.last() }
      config
    }
    // 零、定排法。整篇排要栏内至少有三项（不然空出一栏），并且 9.4 磅下不用拿掉过半的配图；
    // 否则接排。接排仍排不下时依次退让：去掉头版的导读，再从最后一篇起把消息改作简讯
    // （栏内至少留一篇）。
    let whole = variant(0, true)
    let columns-items = whole.stories.len() - 1 + (if page.number == 1 { 1 } else { 0 })
    let p = whole
    let config = none
    if columns-items >= 3 {
      let found = configs-of(whole, false).find(c => measure-page(whole, 9.4pt, (), c).total <= limit)
      if found != none and found.lead and found.keep * 2 >= whole.stories.len() { config = found }
    }
    let demoted = 0
    if config == none {
      let most = calc.max(0, page.stories.len() - 2)
      for k in range(0, most + 1) {
        for index in (true, false) {
          if config == none and (index or page.number == 1) {
            let q = variant(k, index)
            let found = pick(q, true)
            if found != none { p = q; config = found; demoted = k }
          }
        }
      }
      // 怎么都排不下：能改的都改作简讯，接排，续到下一页。
      if config == none {
        p = variant(most, false)
        demoted = most
        config = configs-of(p, true).last()
      }
    }
    let reserve = p.at("reserve", default: ())
    let fits(size, extra) = measure-page(p, size, extra, config).total <= limit
    // 一、正文取 10.5 到 8.6 磅之间排得下的最大字号。
    let chosen = largest-fitting(body-sizes, s => fits(s, ()))
    let size = if chosen == none { smallest } else { chosen }
    // 二、字号到上限仍有空余时，补进尽量多的候补简讯。
    let count = 0
    if chosen == body-sizes.first() and reserve.len() > 0 {
      let k = largest-fitting(range(reserve.len(), 0, step: -1), k => fits(size, reserve.slice(0, k)))
      if k != none { count = k }
    }
    let extra = reserve.slice(0, count)
    // 三、候补用完仍有空余时，正文放大到 12 磅以内。
    if chosen == body-sizes.first() and count == reserve.len() {
      let larger = largest-fitting(range(0, 30).map(i => 12pt - i * 0.05pt), s => fits(s, extra))
      if larger != none { size = larger }
    }
    // 四、按选定的字号排版，各栏撑满剩下的高度。
    let m = measure-page(p, size, extra, config)
    let target = calc.max(m.plan.natural, limit - m.top - m.bottom)
    // 三块用 stack 无间距地叠起来，与分别测量的高度一致。
    stack(
      dir: ttb,
      spacing: 0pt,
      block(width: 100%, at-size(size, m.parts.top)),
      if m.plan.cols.any(c => c.len() > 0) { render-columns(m.plan, target, size) },
      block(width: 100%, at-size(size, m.parts.bottom)),
    )
    [#metadata((board: p.board, size: repr(size), ratio: config.ratio, keep: config.keep, lead: config.lead, flow: config.flow, index: p.at("index", default: true), extra: count, demoted: demoted, natural: m.total, limit: limit)) <fill>]
  })
}

// ---------------------------------------------------------------------------
// 评论版：本报评论在上（通栏标题，正文三栏），短评在下，三篇一排、各占一栏。
// 每篇短评配所评稿件的图片（有的话）并注明所评的稿件。在 13 到 8.6 磅之间取排得进一页的
// 最大正文字号；还有空余时把短评的配图加高。
// ---------------------------------------------------------------------------

// 按稿件编号找出它所在的版面与稿件。
#let find-article(id) = {
  for p in data.pages {
    if p.kind == "news" {
      for a in p.stories + p.briefs {
        if a.article_id == id { return (page: p, article: a) }
      }
    }
  }
  none
}

#let opinion-text(o) = {
  set text(font: kai, size: 1.08em)
  set par(leading: 0.9em, spacing: 0.9em, first-line-indent: (amount: 2em, all: true), justify: true)
  for p in o.paragraphs { par(p) }
}

#let opinion-main(o) = block(width: 100%, fill: tint, inset: (x: 14pt, y: 12pt), stroke: (top: 2pt + red), {
  set par(first-line-indent: 0pt)
  label-text(o.column, size: 1.2em)
  v(4pt)
  align(center, par(justify: false, text(weight: 900, size: 2.5em, o.title)))
  v(2pt)
  align(center, if o.byline == data.editor {
    grid(columns: 2, column-gutter: 2mm, align: horizon, image(icon, height: 2.6em), text(font: sans, size: 0.9em, fill: muted, o.byline))
  } else {
    text(font: sans, size: 0.9em, fill: muted, o.byline)
  })
  v(8pt)
  balanced-columns(3, opinion-text(o))
})

#let opinion-short(o, img-h) = {
  set par(first-line-indent: 0pt)
  let found = if opt(o, "subject") == none { none } else { find-article(o.subject) }
  let img = if found == none { none } else { opt(found.article, "image") }
  label-text(o.column, size: 1em)
  v(3pt)
  par(justify: false, text(weight: 900, size: 1.55em, top-edge: "ascender", bottom-edge: "descender", o.title))
  if found != none {
    par(justify: false, text(font: sans, size: 0.78em, fill: muted, "评第" + str(found.page.number) + "版《" + found.article.headline + "》"))
  }
  v(4pt)
  if img != none and img-h != none { figure-block(img, img-h) }
  opinion-text(o)
  align(right, text(font: sans, size: 0.85em, fill: muted, o.byline))
}

#let render-opinion(p) = {
  [#metadata((board: p.board, number: p.number)) <board>]
  let main = p.opinions.first()
  let shorts = p.opinions.slice(1)
  let last = p.number == data.pages.len()
  layout(region => {
    let limit = region.height / 1pt - 2
    let width = region.width / 3 - gutter
    // 短评三篇一排；一排里各篇的配图一样高。
    let rows = range(0, shorts.len(), step: 3).map(i => shorts.slice(i, calc.min(i + 3, shorts.len())))
    let whole(size, img-h) = at-size(size, {
      opinion-main(main)
      for row in rows {
        v(1.2em)
        grid(
          columns: (1fr,) * 3,
          column-gutter: 0pt,
          inset: (x: gutter / 2, y: 0pt),
          stroke: (x, _) => if x > 0 { (left: hairline) } else { none },
          ..row.map(o => opinion-short(o, img-h)),
        )
      }
      if last { colophon }
    })
    let height(size, img-h) = measure(block(width: region.width, whole(size, img-h))).height / 1pt
    let base = width * 0.42
    let sizes = range(0, 89).map(i => 13pt - i * 0.05pt)
    // 先带着配图找字号；最小字号也排不下时不配图。
    let chosen = largest-fitting(sizes, s => height(s, base) <= limit)
    let pictured = chosen != none
    if chosen == none { chosen = largest-fitting(sizes, s => height(s, none) <= limit) }
    let size = if chosen == none { sizes.last() } else { chosen }
    // 还有空余时把配图加高，最高到栏宽的 0.8 倍。
    let img-h = if not pictured { none } else {
      let spare = (limit - height(size, base)) * 1pt
      calc.min(width * 0.8, base + spare / calc.max(1, rows.len()))
    }
    whole(size, img-h)
    [#metadata((board: p.board, size: repr(size))) <fill>]
  })
}

// ---------------------------------------------------------------------------
// 深度报道版：通栏标题、提要，正文三栏，大事记与参考材料排在正文之后。
// 在 11.5 到 8.6 磅之间取排得进一页的最大正文字号；8.6 磅仍排不下就续到下一页。
// ---------------------------------------------------------------------------

#let feature-head(f) = {
  set par(first-line-indent: 0pt)
  v(4pt)
  head(f, 3.2em, centered: true)
  v(4pt)
  align(center, text(font: sans, size: 0.85em, fill: muted, f.byline))
  v(6pt)
  block(width: 100%, fill: tint, inset: (x: 12pt, y: 9pt), stroke: (top: 1.2pt + red, bottom: 1.2pt + red), {
    set text(font: kai, size: 1.12em)
    set par(justify: true, leading: 0.75em)
    text(font: sans, weight: "bold", fill: red, size: 0.85em, "提要")
    h(0.6em)
    f.summary
  })
  v(10pt)
}

#let feature-body(f) = {
  let img = opt(f, "image")
  if img != none {
    // 配图在第一栏顶端，最多占栏宽的 0.75 倍高。
    layout(size => {
      let h = calc.min(size.width * img.height / img.width, size.width * 0.75)
      figure-block(img, h)
    })
  }
  for c in f.chapters {
    block(above: 1.1em, below: 0.6em, sticky: true, {
      set par(first-line-indent: 0pt)
      text(font: sans, weight: "bold", fill: red, size: 1.15em, c.heading)
    })
    for p in c.paragraphs { par(p) }
  }
  if f.timeline.len() > 0 {
    block(width: 100%, above: 1.4em, fill: tint, inset: 8pt, stroke: (top: 1.2pt + red), {
      set par(first-line-indent: 0pt, justify: false, leading: 0.6em, spacing: 0.55em)
      label-text("大事记", size: 1.05em)
      v(3pt)
      for m in f.timeline {
        par({ text(weight: "bold", m.date); h(0.5em); m.event })
      }
    })
  }
  if f.sources.len() > 0 {
    block(width: 100%, above: 1.2em, {
      set par(first-line-indent: 0pt, justify: false, leading: 0.5em, spacing: 0.45em)
      set text(size: 0.78em, fill: muted)
      text(weight: "bold", fill: red, "参考材料")
      for x in f.sources {
        par({ link(x.url, text(weight: "bold", fill: ink, x.media)); "　"; x.title })
      }
    })
  }
}

#let render-feature(p) = {
  [#metadata((board: p.board, number: p.number)) <board>]
  let f = p.feature
  let last = p.number == data.pages.len()
  layout(region => {
    let limit = region.height / 1pt - 2
    let whole(size) = at-size(size, { feature-head(f); balanced-columns(3, feature-body(f)); if last { colophon } })
    let fits(size) = measure(block(width: region.width, whole(size))).height / 1pt <= limit
    let sizes = range(0, 59).map(i => 11.5pt - i * 0.05pt)
    let chosen = largest-fitting(sizes, fits)
    if chosen != none {
      whole(chosen)
    } else {
      // 一页排不下：正文用最小字号，三栏自然续到下一页。
      at-size(sizes.last(), { feature-head(f); columns(3, gutter: gutter, feature-body(f)); if last { colophon } })
    }
    [#metadata((board: p.board, size: repr(chosen))) <fill>]
  })
}

#for (i, p) in data.pages.enumerate() {
  if i > 0 { pagebreak() }
  if p.kind == "feature" { render-feature(p) } else if p.kind == "opinion" { render-opinion(p) } else { render-page(p) }
}
