// 《文々。新聞》的版式。数据来自同目录的 paper.json，由 aya 生成。
// 稿件文字一律以字符串形式放进版面，不当作 Typst 标记解析。

#let data = json("paper.json")

// Typst 0.14 不支持可变字体，这里只用静态字体：思源宋体 CN（Typst 里叫 Source Han Serif）作正文与标题，
// 微软雅黑作电头、栏目名等小字，霞鹜文楷作报头与评论；思源等宽 K 兜底韩文。
#let serif = ("Source Han Serif", "Source Han Mono K")
#let sans = ("Microsoft YaHei", "Source Han Mono K")
#let kai = ("LXGW WenKai", "Source Han Serif")
#let ink = rgb("#1b1b1b")
#let red = rgb("#b3121c")
#let paper-tint = rgb("#f7f2e8")

#let opt(record, key) = record.at(key, default: none)

#set document(title: data.masthead + " " + data.date_text, author: data.editor)
#set text(font: serif, size: 9.3pt, lang: "zh", region: "cn", fill: ink)
#set par(justify: true, leading: 0.62em, spacing: 0.62em, first-line-indent: (amount: 2em, all: true))

// 版眉：第一版是报头，其余各版写版次、版名、报名与日期。续版沿用上一个版名。
#let header = context {
  let current = here().page()
  if current > 1 {
    let marks = query(<board>).filter(m => m.location().page() <= current)
    let mark = if marks.len() > 0 { marks.last().value } else { (board: "", number: current) }
    set par(first-line-indent: 0pt)
    grid(
      columns: (1fr, auto, 1fr),
      align: (left + bottom, center + bottom, right + bottom),
      text(font: sans, size: 9pt, "第" + str(mark.number) + "版"),
      text(font: sans, weight: "bold", size: 13pt, fill: red, tracking: 3pt, mark.board),
      text(font: sans, size: 9pt, data.masthead + "　" + data.date_text),
    )
    v(-3pt)
    line(length: 100%, stroke: 1.4pt + red)
  }
}

#let footer = context {
  set par(first-line-indent: 0pt)
  line(length: 100%, stroke: 0.4pt + luma(140))
  v(-6pt)
  grid(
    columns: (1fr, auto),
    text(font: sans, size: 7pt, fill: luma(90), data.masthead + "·" + data.subtitle + "　综合东亚及各国主流媒体报道　本报由射命丸文主编，aya 自动编辑"),
    text(font: sans, size: 7pt, fill: luma(90), "第 " + str(here().page()) + " 页"),
  )
}

#set page(paper: "a3", margin: (x: 13mm, top: 21mm, bottom: 15mm), header: header, footer: footer, header-ascent: 25%)

// 报头。
#let masthead = {
  set par(first-line-indent: 0pt)
  grid(
    columns: (1fr, auto),
    column-gutter: 8mm,
    {
      text(font: kai, weight: "bold", size: 76pt, fill: red, tracking: 2pt, data.masthead)
      v(-14pt)
      text(font: sans, size: 10pt, tracking: 3pt, fill: luma(60), "BUNBUNMARU SHIMBUN　·　" + data.subtitle)
    },
    align(bottom, block(width: 64mm, stroke: 0.8pt + red, inset: 8pt, {
      set text(font: sans, size: 9pt)
      text(size: 12.5pt, weight: "bold", data.date_text)
      linebreak()
      "今日 " + str(data.pages.len()) + " 版"
      linebreak()
      "主编　" + data.editor
      linebreak()
      text(fill: luma(80), "幻想乡 · 鸦天狗报社")
    })),
  )
  v(4pt)
  line(length: 100%, stroke: 2.6pt + red)
  v(-8pt)
  line(length: 100%, stroke: 0.6pt + red)
}

// 标题：引题、主题、副题。
#let head(s, size, centered: false) = {
  // 行框按字体的上伸、下伸部计算，大字号标题与引题、副题才不会相互压叠。
  set text(top-edge: "ascender", bottom-edge: "descender")
  set par(first-line-indent: 0pt, justify: false, leading: 0.18em, spacing: 0.25em)
  set align(if centered { center } else { left })
  let kicker = opt(s, "kicker")
  let sub = opt(s, "subheadline")
  if kicker != none { par(text(font: sans, size: size * 0.48, fill: luma(45), kicker)) }
  par(text(font: serif, weight: 900, size: size, s.headline))
  if sub != none { par(text(font: serif, weight: "semibold", size: size * 0.52, sub)) }
}

// 各方报道：每家媒体的角度，媒体名链接到原文。
#let sources-block(s) = {
  if s.sources.len() > 0 {
    set text(font: kai, size: 7.6pt, fill: luma(45))
    set par(first-line-indent: 0pt, leading: 0.42em, spacing: 0.42em, justify: false)
    block(above: 0.55em, inset: (left: 5pt), stroke: (left: 1.2pt + luma(175)), {
      text(font: sans, weight: "bold", size: 7.4pt, fill: red, "各方报道")
      for src in s.sources {
        linebreak()
        link(src.url, text(font: sans, weight: "bold", src.name))
        if src.note != "" { "：" + src.note }
      }
    })
  }
}

// 电头、导语、主体、背景。
#let story-text(s) = {
  par({
    text(font: sans, weight: "bold", "本报" + s.dateline + "综合电")
    h(0.6em)
    s.lead
  })
  for p in s.body { par(p) }
  let bg = opt(s, "background")
  if bg != none { par(bg) }
  sources-block(s)
}

#let divider = line(length: 100%, stroke: 0.4pt + luma(120))

// 栏内的一篇消息。
#let story(s, size: 14pt) = block(width: 100%, breakable: true, above: 0.8em, below: 0.8em, {
  head(s, size)
  v(0.3em)
  story-text(s)
})

// 平衡分栏：先量出正文在单栏里的高度，再把分栏块的高度定为它的 1/n，文字就会均匀地流进各栏。
#let gutter = 5mm
#let balanced-columns(n, body) = layout(size => {
  let width = (size.width - (n - 1) * gutter) / n
  let height = measure(block(width: width, body)).height
  block(width: 100%, height: height / n + 2.6em, columns(n, gutter: gutter, body))
})

// 版面头条：标题通栏居中，正文平衡地分成三栏。
#let lead-story(s, size) = {
  v(4pt)
  head(s, size, centered: true)
  v(5pt)
  balanced-columns(3, story-text(s))
  line(length: 100%, stroke: 1pt + ink)
}

#let brief(b) = par({
  text(font: sans, weight: "bold", b.headline)
  h(0.5em)
  b.lead
  if b.sources.len() > 0 {
    h(0.3em)
    text(size: 7pt, fill: luma(80), "（" + b.sources.map(x => x.name).join("、") + "）")
  }
})

// 简讯：通栏的一条红线和栏名，内容平衡地分成若干栏。
#let briefs-block(items, n: 4) = {
  if items.len() > 0 {
    block(width: 100%, above: 0.8em, stroke: (top: 1.6pt + red), inset: (top: 5pt), {
      text(font: sans, weight: "bold", size: 11pt, fill: red, tracking: 6pt, "简讯")
      v(2pt)
      set par(first-line-indent: 0pt, spacing: 0.55em)
      balanced-columns(n, for b in items { brief(b) })
    })
  }
}

#let index-box = block(width: 100%, breakable: false, stroke: 0.7pt + ink, inset: 7pt, above: 1em, {
  set par(first-line-indent: 0pt, justify: false, spacing: 0.3em)
  text(font: sans, weight: "bold", size: 11pt, "今日导读")
  for p in data.pages.slice(1) {
    v(4pt)
    par(text(font: sans, weight: "bold", size: 8.6pt, fill: red, "第" + str(p.number) + "版　" + p.board))
    for s in p.stories.slice(0, calc.min(3, p.stories.len())) {
      par(text(size: 8.2pt, "· " + s.headline))
    }
  }
})

#let commentary-box = block(width: 100%, breakable: true, fill: paper-tint, inset: 8pt, above: 1em, stroke: (top: 2pt + red), {
  set par(first-line-indent: 0pt)
  text(font: sans, weight: "bold", size: 9.5pt, fill: red, tracking: 2pt, "文文评论")
  v(2pt)
  par(text(font: kai, weight: "bold", size: 15pt, data.commentary_title))
  v(2pt)
  set text(font: kai, size: 9.4pt)
  set par(first-line-indent: (amount: 2em, all: true))
  for p in data.commentary { par(p) }
  align(right, text(font: kai, weight: "bold", "射命丸文"))
})

#let colophon = block(width: 100%, above: 1.2em, stroke: (top: 0.6pt + luma(120)), inset: (top: 4pt), {
  set text(font: sans, size: 6.8pt, fill: luma(70))
  set par(first-line-indent: 0pt, justify: false, spacing: 0.35em)
  par(text(weight: "bold", "本期说明"))
  for entry in data.colophon { par(entry) }
})

// 估算一篇稿件占的篇幅（字数），用来把稿件分配到各栏。
#let story-weight(s) = {
  let bg = opt(s, "background")
  s.headline.len() * 4 + s.lead.len() + s.body.map(x => x.len()).sum(default: 0) + (if bg == none { 0 } else { bg.len() }) + s.sources.map(x => x.note.len() + 30).sum(default: 0) + 120
}

// 依次把每一项放进当前最短的一栏，保持阅读顺序大致从左到右、从上到下。
#let balance(entries, n) = {
  let cols = range(n).map(_ => ())
  let heights = range(n).map(_ => 0)
  for (weight, body) in entries {
    let shortest = 0
    for i in range(n) { if heights.at(i) < heights.at(shortest) { shortest = i } }
    cols.at(shortest).push(body)
    heights.at(shortest) += weight
  }
  cols
}

// 栏与栏之间加细竖线。
#let column-grid(cols) = grid(
  columns: (1fr,) * cols.len(),
  column-gutter: 0pt,
  inset: (x: 2.6mm, y: 0pt),
  stroke: (x, _) => if x > 0 { (left: 0.4pt + luma(150)) } else { none },
  ..cols.map(items => items.join(divider)),
)

// 一个版面的内容。
#let page-content(p) = {
  let stories = p.stories
  let rest = stories.slice(calc.min(1, stories.len()))
  if p.number == 1 {
    masthead
    if stories.len() > 0 { lead-story(stories.first(), 30pt) }
    // 头版：前三栏是要闻，第四栏是导读与评论。
    let cols = balance(rest.map(s => (story-weight(s), story(s, size: 15pt))), 3)
    cols.push((index-box, commentary-box))
    column-grid(cols)
    briefs-block(p.briefs)
  } else {
    if stories.len() > 0 { lead-story(stories.first(), 23pt) }
    if rest.len() > 0 { column-grid(balance(rest.map(s => (story-weight(s), story(s))), 4)) }
    briefs-block(p.briefs)
    if p.number == data.pages.len() { colophon }
  }
}

// 每一版尽量排在一页里：从正常字号起试排，放不下就逐级缩小正文字号（标题不变）。
#let body-sizes = (9.3pt, 9pt, 8.7pt, 8.4pt, 8.1pt, 7.8pt, 7.6pt)

#let render-page(p) = {
  [#metadata((board: p.board, number: p.number)) <board>]
  layout(region => {
    let fits(size) = measure(block(width: region.width, {
      set text(size: size)
      page-content(p)
    })).height <= region.height
    let chosen = body-sizes.find(fits)
    set text(size: if chosen == none { body-sizes.last() } else { chosen })
    page-content(p)
  })
}

#for (i, p) in data.pages.enumerate() {
  if i > 0 { pagebreak() }
  render-page(p)
}
