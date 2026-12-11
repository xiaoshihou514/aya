# aya（射命丸文）

射命丸文是幻想乡新闻社的主编。这个智能体每天抓取东亚、东南亚主流媒体的当日新闻，再从欧美、俄罗斯、南亚、中东、拉美、非洲等地的媒体里挑出与东亚有关的报道，整理成一期中文日报《東亞視界》。

它是[白泽](https://github.com/xiaoshihou514/baize)（pi-ai 的 Haskell 迁移）与[陆吾](https://github.com/xiaoshihou514/luwu)（pi-agent-core 的 Haskell 迁移）的第一个使用者。作为使用者的感想见 [使用感想.md](使用感想.md)。

## 流程

1. **采集**（不经过模型）：并发抓取 `sources.json` 里的约 180 个源，包括 RSS、电子版版面、网页文章链接和央视的 JSONP 接口；只保留时间窗内的条目。外围源（东亚以外）的条目要先提到东亚才保留，关键词有多个语种，写在 `aya.json` 里。结果写进 `out/日期/collection.json`。
2. **分区编辑按地区采写**：中国大陆、中国港澳台、日本、朝鲜半岛、东南亚、外部视角六个分区，各由一个陆吾智能体负责。它读本分区的标题，必要时用 `read_article` 细读正文，按消息体裁写成稿件：引题、主题、副题、电头、导语、主体、背景；次要的事件写成简讯。稿件用 `submit_stories` 提交，并注明建议的版面。标题太多的分区会拆成几次运行。
3. **主编按版面编排**：射命丸文本人把各分区的稿件编进六个版：要闻、经济民生、时政外交、经济科技、安全社会、国际视野。她选定全报头条和各版头条，合并不同分区写的同一事件，必要时改写标题，并写一篇署名的“东亚时评”，最后用 `publish_edition` 交版。主编可以用 `view_story` 看稿件全文，用 `search_items` 检索全部条目补充来源，用 `read_article` 核实。
4. **出版**：程序按稿件编号和条目编号填入媒体名、原标题和链接，模型不经手任何链接。输出 Markdown 版 `report.md`，再用 Typst 模板排出报纸版式的 `report.pdf`。

提交工具会检查结构、编号与措辞，例如条目编号不存在、体裁是消息却没有主体、间接引语用了“说”、一篇里反复写“据……报道”、用了口语词、评论用了人设口吻。重复安排、多余的头条、漏排的重要稿件由程序自动修正。没通过的提交以工具错误返回，模型改正后重交。主模型的产出不合格时（没有提交、篇数太少、中文比例过低、超时），自动换备用模型重跑，换模型的经过记在报纸末尾的“本期说明”里。

## 写作规范

`prompts/写作规范.md` 在运行时读入分区编辑和主编的系统提示词，改动后不需要重新编译。规范依据中文新闻学的通行说法：

- 消息由标题、导语、主体、背景、结尾组成，按倒金字塔结构安排事实（[新闻写作知识](https://mooc1.chaoxing.com/mooc-ans/ztnodedetailcontroller/visitnodedetail?courseId=202144311&knowledgeId=132833568)、[重新认识消息](https://www.peopleapp.com/rmharticle/30018435742)）；
- 标题分引题、主题、副题，主题必须是实题，消息的副题不加破折号（[消息标题的制作](https://www.peopleapp.com/rmharticle/30009590873)、[澳门教育局教案](https://mirror1.dsedj.gov.mo/tplan/2019/plan/G011.pdf)）；
- 消息头分讯头和电头，报纸的外地稿用“本报某地某日电”（[消息头的处理技巧和规范](https://yyxz.cust.edu.cn/xyyywxz/xwxz/b57fc8f59b98425294443e2edef6dae4.htm)）；
- 简讯一二百字，一事一报，只写何时、何地、何事（[简明消息](https://baike.baidu.com/item/%E7%AE%80%E6%98%8E%E6%B6%88%E6%81%AF/12752727)）；
- 交代消息来源，平衡呈现各方说法，用事实说话（[中国记协：如何坚持真实、客观、公正](http://www.zgjx.cn/2021-06/08/c_139995343.htm)）；
- 规范用语按新华社《新闻信息报道中的禁用词和慎用词》2016 年修订版（[全文](https://finance.sina.cn/2024-05-15/detail-inavhvsp3247824.d.html)）；
- 引述动词参照新华网、人民日报、央视等 76 篇当日稿件的实际用法：消息来源只交代一次，间接引语用“表示”“指出”“介绍”，不用“说”和“报道说”；
- 评论按新闻评论教材的论点、论据、论证与引论、本论、结论结构写（[新闻评论教程](https://cxstar.com/Book/Detail?packageruid=25f8e7ac012727XXXX&ruid=30cd747f000099XXXX)），以本报评论员的身份写作，不用人设口吻。

## 版式与配图

`templates/paper.typ` 是 A3 报纸版式：报头是射命丸文的头像（`templates/icon.png`）加红色宋体“東亞視界”，出版方为幻想乡新闻社；头版有通栏头条、三栏要闻（导读在第三栏顶端）和通栏的“东亚时评”；内页是本版头条、三栏稿件和简讯。来源只有一家时列一行，几家时列“各方说法”（最多六家）。字体只用静态字体（Typst 0.14 不支持可变字体）：思源宋体 CN 用于正文和标题，微软雅黑用于版名、栏名，霞鹜文楷用于评论。

**配图**（`src/Aya/Images.hs`）：出版时逐篇稿件按来源顺序打开原文网页，取 `og:image`、`twitter:image`；没有时取正文里地址带日期、且与文章日期相差三天以内的图片（电子版网站除外）。全站通用的分享图、标志、占位图按文件名过滤，被几篇稿件共用的图也不用。下载后用 ImageMagick 转成 JPEG，长边不超过 1400 像素；宽度不足 400 像素、长宽比过于极端，或灰度熵低于 0.4 的丢掉（大面积纯色多半是标志，分享图地址是散列值时只能这样识别）。图下注明来源媒体。结果缓存在出版目录的 `images/` 里。`aya.json` 的 `fetchImages` 可以关掉配图。

**动态排版**：每一版按下面的顺序决定版式，目标是排进一页、不留空白：

1. 配图的退让：先依次把栏内配图的基本高度缩到栏宽的 0.62、0.5、0.4 倍，再从最次要的稿件起逐篇拿掉配图，取第一个能让正文达到 9.4 磅的方案；版面头条的配图比字号优先，必要时正文降到 8.6 磅也保留它。
2. 正文字号：在 10.5 到 8.6 磅之间二分查找排得下的最大字号，标题随正文按比例缩放。
3. 版面有空余时，从“候补简讯”（建议放在本版、但主编没用的稿件）里按重要性补进简讯栏；候补用完还有空余，正文放大到 12 磅以内。
4. 分栏：先按实测高度贪心分配，再反复移动、交换稿件，使各栏“加高配图也填不满的空余”之和最小。
5. 撑满：各栏撑到同一高度，剩余空间先分给本栏的配图加高（裁切比例随之变化，最多到栏宽的 0.9 倍），还剩下的平均分到稿件间隔。版面头条有配图时，正文两栏、图片占第三栏，与正文等高。

换字体或版式只需改模板，数据来自出版目录的 `paper.json`；模板目录里的图片会一并复制过去。`aya render 目录` 用已有结果重新取图、排版，不调用模型。

## 用法

需要 GHC 9.14.2（或 9.12.4）与 cabal 3.18，以及 `typst` 和 ImageMagick（`magick`）。白泽和陆吾的 0.2.1 通过 Git 标签引入，见 `cabal.project`。

所有产物都写进一个输出目录，用全局参数 `--out` 指定（写在子命令之前）；不指定时是 `out/<日期>`。约定统一用 `out/<日期>`，`out/` 不进 git。

```sh
cabal build
export GEMINI_API_KEY=…                                   # 用 Google 的模型时
cabal run aya -- smoke                                    # 用一次工具调用检查模型接入
cabal run aya -- smoke local-proxy:gpt-5.6-luna
cabal run aya -- --out out/2026-12-11 collect             # 只采集
cabal run aya -- --out out/2026-12-11 run                 # 采集并出报
cabal run aya -- --out out/2026-12-11 run --collection out/2026-12-11/collection.json   # 复用采集结果
cabal run aya -- --out out/2026-12-11 run --collection out/2026-12-11/collection.json \
                                          --desks out/2026-12-11/desks.json          # 复用分区稿件，只重跑主编
cabal run aya -- run --model local-proxy:gpt-5.6-luna --no-fallback                    # 指定模型
cabal run aya -- run --desk 日本 --desk 东南亚                                          # 只跑部分分区（调试用）
cabal run aya -- render out/2026-12-11                    # 用已有结果重新取图、排版，不调用模型
```

一期日报大约需要 30 到 45 分钟：采集不到一分钟，七次分区编辑每次同时跑三个，最后一次主编。主模型超时会额外占用时间，熔断后剩下的步骤直接用备用模型。

## 配置

除了 `llm.proxies` 里的反代，白泽的全部内置提供商都可以直接用，模型取自白泽编译时嵌入的目录，密钥按白泽的规则从环境变量读取，例如 Google 读 `GEMINI_API_KEY`、Anthropic 读 `ANTHROPIC_API_KEY`。

`aya.json`：

| 字段 | 含义 |
| --- | --- |
| `llm.primaryModel`、`llm.fallbackModel` | 主模型与备用模型，写成“提供商:模型”。默认 `local-proxy:gpt-5.6-luna`（思考强度 xhigh）与 `local-proxy:cursor/grok-4.7`；也可以用白泽内置的提供商，例如 `google:gemini-4-hydrogen`（免费档每天只有 20 次请求，一期日报不够用） |
| `llm.proxies` | OpenAI 兼容的反代：`id`、`baseUrl`（含 `/v1`）、`apiKeyEnv`（不设置时用占位密钥）、`models`、`contextWindow`。`models` 的每一项可以只写编号，也可以写成 `{"id": …, "reasoning": true}`，支持推理的模型按思考强度发送 `reasoning_effort`。默认登记了本机反代 `http://127.0.0.1:10100/v1` 上的 `cursor/grok-4.7` 与 `gpt-5.6-luna` |
| `llm.thinkingLevel` | 推理模型的思考强度：`minimal`、`low`、`medium`、`high`、`xhigh` |
| `llm.maxTokens`、`llm.timeoutMs`、`llm.maxRetries` | 每次请求的输出上限、超时与重试 |
| `windowHours` | 时间窗，默认 24 小时；只给日期的源按东八区日期判断 |
| `maxHeadlinesPerRun` | 一次分区编辑最多看多少条标题 |
| `deskReadBudget`、`editorReadBudget` | 每次运行最多细读几篇正文 |
| `maxTurns`、`agentTimeoutMinutes` | 一次智能体运行的轮数上限与总时限 |
| `outerKeywords` | 外围源的预筛关键词；纯拉丁字母的词按整词匹配 |
| `styleFile`、`templateFile` | 写作规范与 Typst 模板 |

`sources.json` 的每一项有 `id`、`name`、`region`、`ring`（`core` 或 `outer`）、`lang`、`kind` 与 `url`。`kind` 的取值：

- `rss`：RSS、Atom 或 RDF；
- `links`：抓网页里匹配 `link` 正则（POSIX ERE）的链接，以锚文字作标题。`follow` 匹配的分页先跟进一层，用于电子版的各个版面；
- `cctv`：央视新闻的 JSONP 接口。

地址里的 `{yyyymm}`、`{yyyy}`、`{mm}`、`{dd}` 按东八区的当天日期替换。

选源的原则、每个源的实测情况和不可用的源见 [research/来源调研.md](research/来源调研.md)。重新测源用 `python3 research/probe.py 列表文件`。

## 产物

输出目录（默认 `out/<日期>`）下有：

- `collection.json`：采集到的全部新闻条目与各源的采集情况；
- `desks.json`：各分区的稿件、所用模型、问题记录与词元用量；
- `editor.json`：主编的编排与评论；
- `images/`：从原文网页取到的配图；
- `paper.json`、`paper.typ`：排版用的数据与 Typst 源码，可以直接 `typst compile paper.typ` 重新编译；
- `report.pdf`、`report.md`：报纸版与 Markdown 版。
