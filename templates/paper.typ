// 《東亞視界》的版式。数据来自同目录的 paper.json，由 aya 生成。
// 稿件文字一律以字符串形式放进版面，不当作 Typst 标记解析。
//
// 可读性的取舍：内页三栏、行距放宽；每一版在 10.5 到 8.8 磅之间取排得进一页的最大正文字号，
// 8.8 磅仍排不下就续到下一页。字号到上限仍有空余时，从本版的候补简讯里补进简讯栏；
// 候补用完仍有空余时，正文再放大到 12 磅以内。
// 标题字号随正文按比例缩放。

#let data = json("paper.json")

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
#let body-sizes = range(0, 35).map(i => 10.5pt - i * 0.05pt)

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
    image("icon.png", height: 34mm),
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
            link(x.url, text(weight: "bold", fill: ink, x.name))
            "　"
            x.note
          })
        }
        if others.len() > 0 {
          par({
            "另有"
            others.map(x => link(x.url, x.name)).join("、")
            "报道。"
          })
        }
      } else {
        par({
          text(weight: "bold", "来源　")
          sources.map(x => link(x.url, x.name)).join("　")
        })
      }
    })
  }
}

// 电头、导语、主体、背景、来源。
#let story-text(s) = {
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

// 栏内的一篇消息。
#let story(s, size: 1.6em) = block(width: 100%, breakable: true, {
  head(s, size)
  v(0.5em)
  story-text(s)
})

// 平衡分栏：先量出正文在单栏里的高度，再把分栏块的高度定为它的 1/n，文字就会均匀地流进各栏。
#let balanced-columns(n, body) = layout(size => {
  let width = (size.width - (n - 1) * gutter) / n
  let height = measure(block(width: width, body)).height
  block(width: 100%, height: height / n + 2.4em, columns(n, gutter: gutter, body))
})

// 估算一篇稿件占的篇幅（字数），用来把稿件分配到各栏。
#let story-weight(s) = {
  let background = opt(s, "background")
  let noted = s.sources.filter(x => x.note != "")
  (s.headline.len() * 5 + s.lead.len() + s.body.map(x => x.len()).sum(default: 0)
    + (if background == none { 0 } else { background.len() })
    + (if s.sources.len() > 1 { noted.slice(0, calc.min(6, noted.len())).map(x => x.note.len() + 30).sum(default: 0) + 60 } else { 60 }) + 150)
}

// 依次把每一项放进当前最短的一栏，阅读顺序大致从左到右、从上到下。
#let balance(entries, n, seed: none) = {
  let cols = range(n).map(_ => ())
  let heights = range(n).map(_ => 0)
  // 预置项（例如头版的导读）固定放在最后一栏的顶端。
  if seed != none {
    let (weight, body) = seed
    cols.at(n - 1).push(body)
    heights.at(n - 1) += weight
  }
  for (weight, body) in entries {
    let shortest = 0
    for i in range(n) { if heights.at(i) < heights.at(shortest) { shortest = i } }
    cols.at(shortest).push(body)
    heights.at(shortest) += weight
  }
  cols
}

// 分好的栏排成网格，栏间是细竖线，同栏稿件之间是细横线。
#let column-grid(cols) = grid(
  columns: (1fr,) * cols.len(),
  column-gutter: 0pt,
  inset: (x: gutter / 2, y: 0pt),
  stroke: (x, _) => if x > 0 { (left: hairline) } else { none },
  ..cols.map(items => items.join({ v(0.9em); line(length: 100%, stroke: hairline); v(0.9em) })),
)

// 版面头条：标题通栏居中，正文平衡地分栏。
#let lead-story(s, size, n) = {
  v(6pt)
  head(s, size, centered: true)
  v(8pt)
  balanced-columns(n, story-text(s))
  v(2pt)
  line(length: 100%, stroke: 0.8pt + ink)
  v(8pt)
}

#let brief(b) = par({
  text(weight: "bold", b.headline)
  h(0.6em)
  b.lead
  if b.sources.len() > 0 {
    h(0.4em)
    text(size: 0.8em, fill: muted, "（" + b.sources.map(x => x.name).join("、") + "）")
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
    for s in p.stories.slice(0, calc.min(3, p.stories.len())) {
      par(text(size: 9.5pt, s.headline))
    }
  }
})

// 东亚时评：头版底部通栏，标题在上，正文平衡地分成三栏，末尾署名配头像。
#let commentary-box = block(width: 100%, breakable: true, fill: tint, inset: (x: 12pt, y: 10pt), above: 1.4em, stroke: (top: 2pt + red), {
  set par(first-line-indent: 0pt)
  label-text("东亚时评", size: 1.2em)
  v(4pt)
  par(justify: false, text(weight: 900, size: 2em, data.commentary_title))
  v(6pt)
  set text(font: kai, size: 1.05em)
  set par(leading: 0.85em, spacing: 0.85em, first-line-indent: (amount: 2em, all: true), justify: true)
  balanced-columns(3, {
    for p in data.commentary { par(p) }
    // 署名旁放主编的头像。
    align(right, grid(
      columns: 2,
      column-gutter: 2mm,
      align: horizon,
      text(weight: "bold", "射命丸文"),
      image("icon.png", height: 10mm),
    ))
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

// 按实测高度分栏：先量出每篇稿件在栏宽下的高度，再依次放进当前最短的一栏。
#let measured-grid(bodies, n, seed: none) = layout(size => {
  let width = size.width / n - gutter
  let height(body) = measure(block(width: width, body)).height / 1pt + 30
  let entries = bodies.map(b => (height(b), b))
  column-grid(balance(entries, n, seed: if seed == none { none } else { (height(seed), seed) }))
})

// 一个版面的内容。头版左边是头条与要闻，右边是导读与评论；内页是本版头条加三栏。
#let page-content(p, extra: ()) = {
  let stories = p.stories
  let rest = stories.slice(calc.min(1, stories.len()))
  if p.number == 1 {
    masthead
    if stories.len() > 0 { lead-story(stories.first(), 3.4em, 3) }
    // 头版：要闻三栏，导读放在第三栏顶端；底部是通栏的东亚时评。
    measured-grid(rest.map(s => story(s, size: 1.7em)), 3, seed: index-box)
    commentary-box
    briefs-block(p.briefs + extra, 3)
  } else {
    if stories.len() > 0 { lead-story(stories.first(), 2.6em, 3) }
    if rest.len() > 0 { measured-grid(rest.map(s => story(s)), 3) }
    briefs-block(p.briefs + extra, 3)
    if p.number == data.pages.len() { colophon }
  }
}

// 每一版尽量排在一页里：正文从 10 磅试排，放不下就逐级缩到 8.8 磅；仍放不下就续到下一页。
#let render-page(p) = {
  [#metadata((board: p.board, number: p.number)) <board>]
  layout(region => {
    let height(size, extra) = measure(block(width: region.width, {
      set text(size: size)
      page-content(p, extra: extra)
    })).height
    let chosen = body-sizes.find(size => height(size, ()) <= region.height)
    let size = if chosen == none { body-sizes.last() } else { chosen }
    // 字号已到上限仍有空余时，补进尽量多的候补简讯。
    let reserve = p.at("reserve", default: ())
    let count = if chosen == body-sizes.first() {
      let fitting = range(reserve.len(), 0, step: -1).find(k => height(size, reserve.slice(0, k)) <= region.height)
      if fitting == none { 0 } else { fitting }
    } else { 0 }
    let extra = reserve.slice(0, count)
    // 候补全部补进仍有空余时，再把正文放大到 12 磅以内，取排得下的最大字号。
    let final = if chosen == body-sizes.first() and count == reserve.len() {
      let larger = range(0, 30).map(i => 12pt - i * 0.05pt).find(s => height(s, extra) <= region.height)
      if larger == none { size } else { larger }
    } else { size }
    set text(size: final)
    page-content(p, extra: extra)
  })
}

#for (i, p) in data.pages.enumerate() {
  if i > 0 { pagebreak() }
  render-page(p)
}
