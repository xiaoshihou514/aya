# aya（射命丸文）

射命丸文是幻想乡新闻社的主编。这个智能体每天抓取东北亚、东南亚、中亚主流媒体的当日新闻，再从欧美、俄罗斯、南亚、中东、拉美、非洲等地的媒体里挑出与这些地区有关的报道，整理成一期中文日报《東亞視界》，再把这一期做成两个视频节目：约十分钟的新闻简报和约二十分钟的深度报告。

它是[白泽](https://github.com/xiaoshihou514/baize)（pi-ai 的 Haskell 迁移）与[陆吾](https://github.com/xiaoshihou514/luwu)（pi-agent-core 的 Haskell 迁移）的第一个使用者。作为使用者的感想见 [使用感想.md](使用感想.md)。

## 流程

1. **采集**（不经过模型）：并发抓取 `sources.json` 里的约 200 个源，包括 RSS、电子版版面、网页文章链接和央视的 JSONP 接口；只保留时间窗内的条目。外围源（东北亚、东南亚与中亚以外）的条目要先提到这些地区才保留，关键词有多个语种，写在 `aya.toml` 里。结果写进 `out/日期/collection.json`。
2. **分区编辑按地区采写**：分区写在 `aya.toml` 的 `[[desks]]` 里，默认有中国大陆、中国港澳台、日本、朝鲜半岛、东南亚、中亚、外部视角七个，各由一个陆吾智能体负责。它读本分区地区的源的标题，以及其他地区的源里标题提到本分区关键词的条目（按内容派稿，例如台湾媒体报道冲绳的稿件也交给日本分区），必要时用 `read_article` 细读正文，按 `news_value` 判断新闻价值、按 `importance_scale` 给稿件的重要性打分、按各版的选稿标准建议版面，写成消息或简讯，用 `submit_stories` 提交。标题太多的分区会拆成几次运行。
3. **主编按版面编排**：射命丸文按 `[[boards]]` 里各版的分工、选稿标准与篇数，把稿件编进各版（默认六版：要闻、经济民生、时政外交、经济科技、安全社会、国际视野），选定全报头条和各版头条，合并不同分区写的同一事件，最后用 `publish_edition` 交版。主编可以用 `view_story` 看稿件全文，用 `search_items` 检索全部条目补充来源，用 `read_article` 核实。
4. **生成基础信息**：程序按稿件编号和条目编号填入媒体名、原标题和链接（模型不经手链接），得到一期的基础信息 `Edition`（`src/Aya/Edition.hs`）：各版稿件、评论、深度报道与本期说明，写进 `edition.base.json`。之后的各步只读写它。
5. **流水线**：`[pipeline] steps` 决定启用哪些步骤，默认三步全开：
   - `feature` **深度报道**：从当期稿件里选一个有持续性、有结构性原因的议题（也可以在配置里指定），用 `search_items`（当日条目）、`search_news`（必应新闻）、`search_wikipedia`（维基百科）检索公开信息，用 `read_page` 细读，写成三千到五千字的解释性报道：提要、分节正文、大事记、参考材料，单独占一版。其中一到两节（不少于正文的四分之一）专讲历史沿革与制度背景：政体、选举制度、主要政党的来历与主张、关键人物、问题是怎样形成的，因为读者未必了解别国的这些情况。来源地址必须出现过在检索结果或读过的网页里；`[policy] exclude_domains` 里的网站直接从结果中去掉。
   - `ideology` **编辑部理念**：按 `[ideology]` 写的办报理念、编辑原则、优先议题与禁忌审读整期报纸：必要时重排要闻版、改选头条，给几篇稿件加编者按，撰写本报评论“东亚时评”和几篇配本期稿件的“短评”：一事一论，动笔前检索公开资料查背景，论点要具体可争辩，含车轱辘话的退回重写。评论与短评合占一版（评论版）。理念只决定取舍、排序与评论的立场，消息本身仍然客观陈述。
   - `copyedit` **语言编辑**：先做固定替换（`replace`，例如“北韩”改“朝鲜”）与标点规范，再由模型逐版通读，只改语言不改事实，每处改动附一句依据。程序丢弃篇幅大改、引入措辞问题的改动。
   每一步写出 `edition.<步骤>.json` 与记录 `step.<步骤>.json`，并在“本期说明”里记一句。
6. **出版**：写出最终的 `edition.json`，输出 Markdown 版 `report.md`，再用 Typst 模板排出报纸版式的 `report.pdf`。
7. **视频**（`aya video`，见下文“视频”）：用这一期做新闻简报（`briefing.mp4`）与深度报告（`deep.mp4`）。画面、配音与合成交给视频框架[真真](../zhenzhen)，它在远程机器上运行。

**避免与前几期雷同**（`[history]`）：出报时读入前两天的报纸（`out/<日期>/edition.json`，旧的输出目录由稿件与编排重新生成）。

- 采集后去掉前几期已经采集过的条目（按链接），它们前几期已经交给过编辑；
- 分区编辑和主编的提示词末尾附上前几期登过的稿件：同一事件没有实质性新进展的不写；有新进展的写成续报，标题与导语突出新进展，`follow_up` 写明新进展；
- 程序按主题与导语开头的字面重合度（汉字两两一组）给稿件标上〔疑似旧闻〕或〔续报〕，主编据此取舍；疑似旧闻不进入自动补稿与候补简讯；前一期的头条事件除非有重大新进展，不再作头条；
- 深度报道不重复前几期的议题，评论不重复前几期的论题。

**并行**：各步改的是基础信息里互不重叠的部分，能同时做的都同时做。

```
采集 ─→ 七个分区同时采写 ─┬─→ 主编编排 ─┬─→ 编辑部理念 ──────┐
                          │             └─→ 语言编辑第一遍 ───┼─→ 语言编辑第二遍 ─┬─→ 排版
                          └─→ 深度报道（按建议版面临时拼版）──┘    配图 ─────────┘
```

- 分区编辑默认七个同时运行（`desk_concurrency`）；
- 深度报道不依赖主编的编排，分区交稿后就按建议版面临时拼出一期、开始选题和检索，与主编同时进行；它引用的稿件编号事后按分区稿件换成正式编号；
- 主编交版后，编辑部理念与语言编辑的第一遍（只改已有稿件的标题与正文）同时开始；语言编辑分批并发（`[copyedit] concurrency`）；
- 三者都完成后合并，语言编辑的第二遍（改新写的编者按、评论与深度报道）与配图同时进行；
- 智能体一轮里的多个工具调用（细读几篇正文、几次检索）由陆吾并行执行。

提交工具会检查结构、编号与措辞，例如条目编号不存在、体裁是消息却没有主体、间接引语用了“说”、一篇里反复写“据……报道”、用了口语词、评论用了人设口吻。重复安排、多余的头条、漏排的重要稿件由程序自动修正。没通过的提交以工具错误返回，模型改正后重交。主模型的产出不合格时（没有提交、篇数太少、中文比例过低、超时），自动换备用模型重跑，换模型的经过记在报纸末尾的“本期说明”里。

## 写作规范

`prompts/写作规范.md` 在运行时读入各编辑的系统提示词，改动后不需要重新编译。规范依据中文新闻学的通行说法：

- 消息由标题、导语、主体、背景、结尾组成，按倒金字塔结构安排事实（[新闻写作知识](https://mooc1.chaoxing.com/mooc-ans/ztnodedetailcontroller/visitnodedetail?courseId=202144311&knowledgeId=132833568)、[重新认识消息](https://www.peopleapp.com/rmharticle/30018435742)）；
- 标题分引题、主题、副题，主题必须是实题，消息的副题不加破折号（[消息标题的制作](https://www.peopleapp.com/rmharticle/30009590873)、[澳门教育局教案](https://mirror1.dsedj.gov.mo/tplan/2019/plan/G011.pdf)）；
- 消息头分讯头和电头，报纸的外地稿用“本报某地某日电”（[消息头的处理技巧和规范](https://yyxz.cust.edu.cn/xyyywxz/xwxz/b57fc8f59b98425294443e2edef6dae4.htm)）；
- 简讯一二百字，一事一报，只写何时、何地、何事（[简明消息](https://baike.baidu.com/item/%E7%AE%80%E6%98%8E%E6%B6%88%E6%81%AF/12752727)）；
- 交代消息来源，平衡呈现各方说法，用事实说话（[中国记协：如何坚持真实、客观、公正](http://www.zgjx.cn/2021-06/08/c_139995343.htm)）；
- 规范用语按新华社《新闻信息报道中的禁用词和慎用词》2016 年修订版（[全文](https://finance.sina.cn/2024-05-15/detail-inavhvsp3247824.d.html)）；
- 引述动词参照新华网、人民日报、央视等 76 篇当日稿件的实际用法：消息来源只交代一次，间接引语用“表示”“指出”“介绍”，不用“说”和“报道说”；
- 评论按新闻评论教材的论点、论据、论证与引论、本论、结论结构写（[新闻评论教程](https://cxstar.com/Book/Detail?packageruid=25f8e7ac012727XXXX&ruid=30cd747f000099XXXX)），以本报评论员的身份写作，不用人设口吻。
- 编者按依附于报道、代表编辑部表态，讲究“精、活、度”：省去由头与论据，直接分析、评判、表态，点到为止（[说说“编者按”的写作](http://ck.xwpx.com/2015/0714/article_538.html)）；不说空话、废话，可有可无、一般化的按语不写（[应用文写作·按语的写作](https://mooc1.chaoxing.com/mooc-ans/ztnodedetailcontroller/visitnodedetail?courseId=200090615&knowledgeId=104210755)）；整体文风按中宣部《关于切实改进文风的意见》，提倡短、实、新，反对假、长、空，要言不烦、意尽言止（[人民网](http://cpc.people.com.cn/n/2012/1228/c87228-20038866.html)）。

## 版式与配图

`templates/paper.typ` 是 A3 报纸版式：报头是射命丸文的头像（`templates/icon.png`）加红色宋体“東亞視界”，出版方为幻想乡新闻社；头版有通栏头条、三栏要闻（导读在第三栏顶端）；内页是本版头条、三栏稿件和简讯；编者按排在电头之前，浅底红线、楷体。评论版上半是通栏的“东亚时评”，下半是短评，三篇一排，各配所评稿件的图片并注明评的是第几版的哪篇稿件，在 13 到 8.6 磅之间取排得进一页的最大字号（没有短评时不设评论版，“东亚时评”排在头版底部）。深度报道版是通栏标题、提要、三栏正文，大事记与参考材料排在正文之后，在 11.5 到 8.6 磅之间取排得进一页的最大字号。来源只有一家时列一行，几家时列“各方说法”（最多六家）。字体只用静态字体（Typst 0.14 不支持可变字体）：思源宋体 CN 用于正文和标题，微软雅黑用于版名、栏名，霞鹜文楷用于评论。

**配图**（`src/Aya/Images.hs`）：出版时逐篇稿件按来源顺序打开原文网页，取 `og:image`、`twitter:image`；没有时取正文里地址带日期、且与文章日期相差三天以内的图片（电子版网站除外）。全站通用的分享图、标志、占位图按文件名过滤，被几篇稿件共用的图也不用。下载后用 ImageMagick 转成 JPEG，长边不超过 1400 像素；宽度不足 400 像素、长宽比过于极端，或灰度熵低于 0.4 的丢掉（大面积纯色多半是标志，分享图地址是散列值时只能这样识别）。图下注明来源媒体。结果缓存在出版目录的 `images/` 里。`aya.toml` 的 `fetch_images` 可以关掉配图。

**动态排版**：每一版按下面的顺序决定版式，目标是排进一页、不留空白：

0. 排法：栏内的稿件有两种排法。**整篇排**是一篇稿件整篇放在一栏里，版面整齐，但一栏只能放整数篇，四篇长稿分到三栏必有一栏放两篇，栏高由它决定，另外两栏大片留白。所以只在栏内至少有三项、并且 9.4 磅下不用拿掉过半配图时才用它；否则**接排**：稿件按先后一篇接一篇地流过各栏，一栏排不完的在下一栏接着排（稿件拆成开头、主体各段、来源几个单元，单元不拆开），取排得下的最小栏高，三栏大致一样高。接排仍排不下时依次退让：去掉头版的导读，再从最后一篇起把消息改作简讯（栏内至少留一篇）；简讯的来源最多列三家。
1. 配图的退让：先依次把栏内配图的基本高度缩到栏宽的 0.62、0.5、0.4 倍，再从最次要的稿件起逐篇拿掉配图，取第一个能让正文达到 9.4 磅的方案；版面头条的配图比字号优先，必要时正文降到 8.6 磅也保留它。
2. 正文字号：在 10.5 到 8.6 磅之间二分查找排得下的最大字号，标题随正文按比例缩放。
3. 版面有空余时，从“候补简讯”（建议放在本版、但主编没用的稿件）里按重要性补进简讯栏；候补用完还有空余，正文放大到 12 磅以内。
4. 分栏：整篇排时先按实测高度贪心分配，再反复移动、交换稿件，使各栏“加高配图也填不满的空余”之和最小；接排时各栏的高度按排出来的内容实测。
5. 撑满：各栏撑到同一高度，剩余空间先分给本栏的配图加高（裁切比例随之变化，最多到栏宽的 0.9 倍），还剩下的分到稿件之间的间隔里（接排时段距也略微拉开）。版面头条有配图时，正文两栏、图片占第三栏，与正文等高。

模板在每一版留下排版记录，可以查每版用的排法、字号与退让：`typst query --root ../.. paper.typ "<fill>"`。

换字体或版式只需改模板，数据来自出版目录的 `paper.json`。模板目录里的图片（报头的图标 `icon.png`，透明底）不复制进出版目录：排版时把 Typst 的根目录放宽到出版目录与模板目录共同的上级目录，用 `--input assets=…` 告诉模板到哪里找。`aya render 目录` 用目录里的 `edition.json` 重新取图、排版，不调用模型。

## 用法

需要 GHC 9.14.2（或 9.12.4）与 cabal 3.18，以及 `typst` 和 ImageMagick（`magick`）。白泽和陆吾通过 Git 引入，见 `cabal.project`：两个库开发版的版本号仍是 0.2.1，改进在标签 `v0.2.1` 之后，所以按提交号引用。

所有产物都写进一个输出目录，用全局参数 `--out` 指定（写在子命令之前）；不指定时是 `out/<日期>`。约定统一用 `out/<日期>`，`out/` 不进 git。

```sh
cabal build
export GEMINI_API_KEY=…                                   # 用 Google 的模型时
cabal run aya -- smoke                                    # 用一次工具调用检查模型接入
cabal run aya -- smoke local-proxy:gpt-5.6-luna
D=out/$(TZ=Asia/Shanghai date +%F)
cabal run aya -- --out $D collect                         # 只采集
cabal run aya -- --out $D run                             # 采集并出报（含流水线）
cabal run aya -- --out $D run --collection $D/collection.json                          # 复用采集结果
cabal run aya -- --out $D run --collection $D/collection.json --desks $D/desks.json    # 复用分区稿件，只重跑主编与流水线
cabal run aya -- --out $D run --collection $D/collection.json --desks $D/desks.json \
                              --editor $D/editor.json                                  # 只重跑流水线
cabal run aya -- run --no-steps                           # 不跑流水线，主编交版后直接出版
cabal run aya -- run --step feature --step copyedit       # 只跑这两步，按给出的顺序
cabal run aya -- steps $D --step copyedit --from $D/edition.ideology.json              # 在已有的一期上单独重跑一步
cabal run aya -- run --model local-proxy:gpt-5.6-luna --no-fallback                    # 指定模型
cabal run aya -- run --desk 日本 --desk 东南亚             # 只跑部分分区（调试用）
cabal run aya -- render $D                                # 用 edition.json 重新取图、排版，不调用模型
```

```sh
cabal run aya -- video $D                                 # 用这一期做两个视频（约 15 分钟，不自动打开）
cabal run aya -- video $D --only briefing --draft         # 只做简报，草稿：不真的配音、低分辨率，看画面与时长
cabal run aya -- video $D --no-render                     # 只写分镜（video/<节目>/storyboard.json）
cabal run aya -- video $D --rerender                      # 不调用模型，用已有的分镜重新出片（例如草稿看过以后）
cabal run aya -- video $D --keep                          # 出完片不清远程的素材，之后还能 --rerender
cabal run aya -- video $D --rerender --proof              # 同上，出片前先看图校对（只调用看图的模型）
cabal run aya -- video $D --script $D/video/deep/storyboard.json   # 不调用模型，按给定的分镜出片
cabal run aya -- smoke --speech                           # 检查视频的配音：主配音与后备配音各真的合成一句
```

一期日报大约需要 20 分钟：采集不到一分钟，分区编辑 6 分钟左右（取决于最慢的一个分区），主编 6 分钟左右（深度报道同时在写），之后的流水线与配图 4 到 5 分钟。主模型超时会额外占用时间，熔断后剩下的步骤直接用备用模型。并发数受反代承受能力限制，反代限流时调低 `desk_concurrency` 与 `[copyedit] concurrency`。

### 视频

`aya video 目录` 用出版目录里的 `edition.json` 做两个节目（`[video] programs`），两个节目同时撰稿，出片一次一个：

- **新闻简报**（`briefing`，约 10 分钟，主播）：编导先定今日主线（一句话，主播在头版画面上说出来），再排串联单（每条另写 2 到 3 个到维基共享资源找资料照片的检索词：主体一个，地点与场景一两个，程序按它们在原文网页的图后面补资料照片；要闻 3 到 4 条（头条 90 到 150 秒，讲成一个有来龙去脉的小故事）、各版要点 2 到 4 条、快讯 3 到 4 条、国际视野 1 到 2 条，宁少勿多，每条分配秒数并写明着重讲哪段来龙去脉；与主线相关的稿件排在一起；全报头条与有伤亡的灾害必进要闻，单一国家或地区不超过四成）；撰稿按段分批并行（要闻每批最多两条，各版要点一批，快讯与国际视野一批；一批稿件多了，画面、节奏、出处的检查此起彼伏，撰稿常在轮数用完前交不了稿），每条只讲一两个要点，配音里的数字大约每 15 秒不超过一个（程序数，超了退回），开写之前程序先从每条稿件的原文网页找图，撰稿把稿件改写成播音稿并设计画面（以实拍与照片为主，每步换图；数字卡、引语卡、主持卡是没有画面时的退路），有图的稿件必须有照片画面，有三张以上可用的图或实拍时文字卡合计不超过这条的三分之一，连续的文字画面不超过 45 秒；本报评论由撰稿转述论点；片头、头版、提要、段落转场与片尾由程序生成。句中的数字必须能在稿件原文里找到，否则退回重写；没有交稿的段落改为导语直读（读满分配的秒数，有图时先配照片）。
- **深度报告**（`deep`，约 20 分钟，旁白；当期没有深度报道时跳过）：材料表是深度报道本身、它引用与细读过的网页（`research/` 里的全文）和相关稿件；总编导先定主线（全片只回答的一个问题、看完要记住的一句结论、一条从冷开场贯穿到结尾的具体线索），再定提纲（4 到 6 个部分，每部分 2 到 5 分钟，是回答这个问题的一步：只讲 2 到 3 个要点，写明在主线上推进了什么、下一部分从哪件事接着讲；至少一个“背景”部分讲历史沿革与制度背景，合计不少于四分之一，并给每部分写到维基共享资源找照片的检索词）；程序同时从材料网页与维基共享资源找图，按部分分好（地图、旗帜不取，文件名、说明或作者显示是台湾当局官方的照片也不取；撰稿能看到共享资源的文件名与说明）；章节撰稿并行写各部分，只讲分到的要点，配音里的数字每分钟不超过 4.5 个（“背景”部分 6 个），每部分至少两个照片或图表画面（三分钟以上的三个），照片与实拍画面至少占一半（图库的图不够时按每张图约 7 秒、每段实拍约 14 秒算），连续的文字画面中间不超过 70 秒、开头不超过 30 秒、结尾不超过 40 秒，“背景”部分要有大事记（有老照片时用剪报拼贴，没有时用文字时间线），可以再检索、细读、找图、做图表（当场核对出处）；统稿写冷开场（讲一件具体的事，带出线索，不设问；字幕条写一句事实，按句换图）、章节导语（一句陈述，说接下来讲哪件事）与结尾（说出结论与事情停在哪里；开头几句配照片，每句带上画面的要点），删去重复与离主线太远的画面；核查把含数字、引语、人名的句子逐句对照原文段落，保留、改写（不能比原句长，免得画面那一步超出时长上限）或删去。

**实拍**（`src/Aya/Video/Footage.hs`）：开写之前程序同时给每条稿件（深度报告是材料网页）找新闻视频：真真的 `find-videos` 找原文网页自己的视频，另按本报标题与中文原文的标题匹配当天前后的央视《新闻联播》分条视频；`fetch-video` 在远程机器上取片、切镜头、出镜头联络表（一页八个镜头，每个镜头首、中、尾三帧，标出字幕与台标）。联络表交给能看图的模型逐个镜头判断：现场、人物采访能用，演播室、记者出镜、图表包装、与稿件无关和不合出版规范的不能用，能用的镜头写一句画面里是什么。撰稿看到每段能用的镜头（编号、起止时间、类型与说明），写 `footage`（全屏实拍；不到 720 像素高的只能用 `tv` 小电视），`cuts` 里写片段与镜头编号，程序核对是不是列给这条稿件、判为能用的镜头，镜头类型按看片的判断填；有可用实拍的稿件第一个镜头必须是实拍。新闻视频不够时，按资料照片的检索词到维基共享资源找视频（横幅、720 线以上、5 秒到 10 分钟，取共享资源转码好的不超过 1080 线的版本），看片时告诉模型这是地点与背景的资料画面，真真按日期标“资料画面”；长镜头在说明里提示可以用入点、出点截成几段。简报每条稿件最多三段（`footage_clips`），深度报告全片最多五段新闻视频，按材料分给用到它的部分，没分到的部分各找一段资料画面。联络表的缩图在 `video/<节目>/clips/`。

新模板也交给了撰稿：`montage`（同一事件三四张照片连切）、`keyword`（关键词叠在前一个画面上）、`source-card`（原文卡：从原文逐字摘一两段并划出一句，配中文要点；程序核对每段都出现在原文里，简报只能摘出报纸时细读过、存在 `research/` 里的原文，深度报告摘材料），深度报告另有 `collage`（剪报拼贴）、`satellite`（卫星影像推到地点）；照片画面可以写 `parallax`（景深视差）。

**地图、人物与关系**：两个节目都能用 `map`（地图）与 `person`（人物卡），深度报告另有 `diagram`（关系图：流程、谱系、环形）与 `compare`（两三方并排比）。地图由撰稿用 `make_map` 做：选真真的九个视野之一（中亚、东亚、东南亚等），给相关国家着色，标几个地点；程序先查地名在不在这个视野里，再交真真预览。深度报告全片最多三个部分用地图、两个部分用关系图，由总编导在提纲里分，每种每部分最多一张，都不算照片画面。视野的领土归属、断续线与称谓由真真逐条核对，通过的才能用；要正式公开发布时，把真真的 `maps.mode` 改成 `human`，只用经人比对过的。人物卡、对比与关系图上的数字真真不查，aya 交稿时逐条拿去和原文核对，对不上的退回。真真为讲解视频做的画布与提问停顿不交给新闻撰稿。

图要过两道**看图**（`src/Aya/Video/Proof.hs`）。撰稿原本只看得到图的尺寸、署名与网页给的说明，看不到图里是什么（维基共享资源按“中国外交部记者会”检索，排在前面的常是台湾当局的记者会；新闻网页的分享图常压着别家电视台的台标）。所以撰稿之前先**预审**：程序找好的候选配图（简报每条稿件的图、深度报告的图库与深度报道的配图）逐张交给能看图的模型（`[[llm.proxies]]` 里写了 `images = true` 的模型，先主模型后备用模型），只查出版规范，不能播的不交给撰稿（撰稿再找图时也不列出），能播的在说明后面写上“图里是：……”，撰稿据此挑图。两个节目定稿之后、出片之前再**校对**：分镜里用到的每张照片连同用到它的每个画面的字幕、地点与配音再看一遍，预审判为不能播的直接去掉。不合出版规范的（“中华民国”旗帜与徽记、台湾当局官方场面、分裂标语、地图、血腥画面、其他电视台的台标等）全片去掉；图文不符的（人、地点或事件对不上）只从那个画面去掉。照片画面没有图了按步拆成主持卡。缩略图在 `video/<节目>/screen/`、`video/<节目>/proof/`，校对结论写进 `video/<节目>/proof.json`。没有能看图的模型时跳过并在日志里警告。用现成的分镜重新出片时默认不看图，加 `--proof` 补做。

画面模板、模板字段的上限、配音（音色、语速、读法词典）、出处检查与成片检查都在真真里，aya 只经它的 `scripts/remote` 调用远程机器上的 `zz`（JSON 进、JSON 出），远程机器的设置在 `~/.config/zhenzhen/remote.env`，不进本仓库。每期的素材与成片放在远程的 `$ZZ_HOME/<remote_dir>/<日期>/`，做完取回出版目录。

**远程工作目录。** `/vol/bitbucket` 是全系共用的盘，常满，满了就出不了片。`[video] remote_env` 给 aya 另指一份远程设置（环境变量 `ZZ_REMOTE_ENV`，先 `source` 真真的那份，再把 `ZZ_DIR` 换成 `/vol/gpudata` 上的目录）。登录跳板机的密钥要在这里写明（`ZZ_SSH_OPTS` 开头加 `-F`，指向一份给跳板机写了 `IdentityFile` 的 ssh 设置）：`-i` 只管最后一台机器，跳板机靠 `ssh-agent`，电脑重启后代理是空的就登录不上。这个目录要在 `gpucluster2` 上用 `ws_allocate <名称> 365` 申请，不能自己建，配额 50 GB，到期前用 `ws_allocate -x` 续；里面 `cache/`、`runs/` 是真目录，`repo`、`tools`、`fonts`、`music`、`depth`、`mapprep`、`racket`、`tts`、`config.json` 是指向真真原工作目录的链接，另放一个空文件 `.aya-owned`，表示归 aya 独占。开工前先试写，写不进去就立刻停下；全部出片并取回后删掉本期目录与缓存，网上找来的图片和实拍也在其中，所以还想 `--rerender` 的要在出片时加 `--keep`。没出成的留着备补做，下一期开工时删掉 20 小时没动过的。没有标记文件的目录一律不删。

画面风格按节目分：简报用真真的“晨报明快”（`[video.briefing] look = "brief"`），深度报告用“夜读纪录”（`[video.deep] look = "documentary"`，深一些的纸、黑底字幕条、胶片颗粒）；`[video] look` 是两个节目共用的默认值，也可以写 `flat`、`diorama`、`editorial`。默认在远程机器上用处理器配音；要用实验室的 GPU，把 `speech_backend` 改成 `command`，`speech_command` 写真真的 `examples/speech-ssh.sh` 与主机别名。

撰稿的写法见 [prompts/播音稿规范.md](prompts/播音稿规范.md)：第一节“讲法”学的是几位做时事解读、国际观察与历史讲述的 B 站作者（句子长而连贯，顺着时间与因果讲，几乎不设问，数字配参照，具体、口语；与本报旧稿的对比数字写在规范里）。`src/Aya/Video/Spoken.hs` 按规范查口播稿：冒号、破折号、“却”字转折、“先把……弄清”“……，为什么……还（却）……”这几种句式与一批套话一处都不许有（片名、部分标题、画面要点也查句式），另查句子的平均长度、短句与问句的个数；漏网的冒号与破折号出片前由程序换成逗号。一句长话可以在逗号处分成几行、分几步换图。智能体交的是“镜头”（模板、数据与逐句配音），程序拼成小分镜交给 `zz` 校验字段与字数、核对出处、逐句查播音稿，不合格的以问题清单退回。真真的质量提示里，日期当数字卡、大事记不到 3 条、各方说法只有一栏、文字卡一步超过 12 秒（只超出半秒以内的只作提醒）、主持卡没有文字或连着几张相同、字幕条写成段落名、同一张图 60 秒内重复、同一种文字卡连用四张以上、有实拍的稿件不以实拍开头、实拍露出外文字幕、实拍镜头停太久，都作为问题退回；小图与照片画面连用只作提醒。照片接照片默认硬切，进入新的一章时程序改成叠化。定稿与出片后把质量提示的条数与节奏指标（非文字画面占比、照片数、最长的连续文字卡段、静止画面占比，以及会动的真实画面占比、实拍占比、纯文字画面占比、画面族数、没有署名的实拍镜头与露出外文字幕的秒数等，没达到目标的写进日志）记进 `step.video.json`，出片后另出一份联络表（每个画面每一步一格）取回到 `video/<节目>/sheet/`，看片之前先过一遍。

### 定时出报

程序本身不定时。每天早上七点半由 systemd 的用户定时器运行 `just today`：先出报，再做视频，都完成后用 Chromium 打开最新一期（视频不自动打开）。视频没做成（例如远程机器登录不上）不影响打开报纸：`today` 里做视频的一行出错时 `just` 照样以成功结束，原因看 `out/<日期>/run.log`。三个单元文件在 [`systemd/`](systemd/) 里：

| 文件 | 作用 |
| --- | --- |
| [`aya.timer`](systemd/aya.timer) | 定时器：每天 07:30 启动 `aya.service` |
| [`aya.service`](systemd/aya.service) | 出报与做视频：在仓库目录里运行 `just today`，成功后启动 `aya-open.service` |
| [`aya-open.service`](systemd/aya-open.service) | 打开报纸：运行 `just open`，等登录了桌面再打开最新一期 |

`just paper`、`just video` 分别只出报、只做视频。

**安装**（需要 systemd 249 以上，`OnSuccess` 从这一版开始支持）：

```sh
mkdir -p ~/.config/systemd/user
cp systemd/aya.service systemd/aya-open.service systemd/aya.timer ~/.config/systemd/user/
systemctl --user daemon-reload
systemctl --user enable --now aya.timer       # 启用定时器；两个服务由定时器和 OnSuccess 启动，不用 enable
loginctl enable-linger                        # 可选：没登录时用户实例也在运行，到点照样出报
```

改了 `systemd/` 里的文件后，重新 `cp` 并 `daemon-reload` 才生效。

**装之前要核对的几处**（单元文件里的 `%h` 是用户的主目录）：

| 设置 | 所在文件 | 含义与改法 |
| --- | --- | --- |
| `WorkingDirectory=%h/Playground/github/agent-hs/aya` | 两个服务 | 仓库所在的目录，`aya.toml`、`sources.json` 与 `out/` 都相对于它。仓库放在别处时两处都要改 |
| `Environment=PATH=…` | 两个服务 | systemd 不读 shell 的配置，这里要包含 `just`、`cabal` 与 `ghc`（ghcup 装在 `~/.ghcup/bin`）、`typst`、`magick`、`chromium-browser`、`ssh`、`rsync` 所在的目录。用 `which` 查到的目录不在其中时补上 |
| `ExecStart=%h/.local/bin/just …` | 两个服务 | `just` 的绝对路径，装在别处时改 |
| `Wants=`、`After=opencodex-proxy.service` | `aya.service` | 先拉起本机 10100 端口的反代（`aya.toml` 的 `[[llm.proxies]]`）。反代不是 systemd 用户服务、或者用的是白泽内置的提供商时，删掉这两行 |
| `SSH_AUTH_SOCK` | 用户实例的环境 | 做视频要经 ssh 登录远程机器。密钥由 ssh-agent 提供时，`systemctl --user show-environment` 里要有 `SSH_AUTH_SOCK`（用 systemd 的 `ssh-agent.service` 时自带），而且到点时密钥已经加进 agent；否则视频这一步登录失败，报纸照常打开 |
| `OnCalendar=*-*-* 07:30:00` | `aya.timer` | 出报时间，按本机时区。例如改成 `Mon..Fri 06:00` 就是工作日早上六点 |
| `Persistent=true` | `aya.timer` | 到点时没开机，开机后补跑一次 |
| `TimeoutStartSec=2h` | `aya.service` | 出报与做视频的时限。出报正常 20 分钟左右，视频 15 分钟左右（12-16 那期：撰稿约 7 分钟，配音与出片约 9 分钟）；主模型超时、换备用模型、撰稿反复退回时会更久 |

用内置提供商而不是反代时，密钥要交给服务：在 `aya.service` 的 `[Service]` 里加一行 `EnvironmentFile=%h/.config/aya.env`，文件里写 `GEMINI_API_KEY=…`，权限设成 600。

浏览器写在 `justfile` 的 `latest` 里（`chromium-browser --new-window`），要换浏览器改那里。

**常用操作**：

```sh
systemctl --user list-timers aya.timer        # 下次什么时候出报
systemctl --user start aya.service            # 现在就出一期并做视频（约 35 分钟，完成后自动打开报纸）
systemctl --user start aya-open.service       # 只打开最新一期
systemctl --user status aya aya-open          # 上一次的结果
journalctl --user -u aya -u aya-open -f       # 出报、视频与打开的日志；也在 out/<日期>/run.log
systemctl --user disable --now aya.timer      # 停用定时出报
```

**为什么打开报纸要单独一个服务**：`aya.service` 是 oneshot 服务，它一结束，systemd 就清理它名下还在运行的进程；浏览器写在它的 `ExecStartPost` 里、哪怕用了 `setsid`，也是刚启动就被关掉（`setsid` 脱离不了控制组）。所以改由 `OnSuccess` 在出报成功后启动 `aya-open.service`，它运行的 `just open` 做两件事：

1. 等桌面会话起来：`graphical-session.target` 激活、用户实例的环境里有了 `WAYLAND_DISPLAY` 或 `DISPLAY`，每 15 秒查一次。开着机没登录、或者开机后由 `Persistent=true` 补跑时，报纸照样先出好，登录之后才打开。
2. 用 `systemd-run --user` 把 `just latest` 放进独立的临时单元：浏览器用的是用户实例的环境（登录后带着图形会话的变量），也不随任何服务结束而关闭。

出报以非零状态退出时（例如配置读不了、找不到模型）不做视频，也不会打开报纸，原因看 `journalctl --user -u aya`。排版失败只在日志里标“失败”，程序照常结束，这时打开的是已有的最新一期，也就是上一期。

## 配置

除了 `llm.proxies` 里的反代，白泽的全部内置提供商都可以直接用，模型取自白泽编译时嵌入的目录，密钥按白泽的规则从环境变量读取，例如 Google 读 `GEMINI_API_KEY`、Anthropic 读 `ANTHROPIC_API_KEY`。

`aya.toml`（键用下划线风格，写错或多余的键直接报错）：

| 键 | 含义 |
| --- | --- |
| `llm.primary_model`、`llm.fallback_model` | 主模型与备用模型，写成“提供商:模型”。默认 `local-proxy:anthropic/claude-opus-5-6`（思考强度 xhigh）与 `local-proxy:gpt-5.6-luna`；也可以用白泽内置的提供商，例如 `google:gemini-4-hydrogen`（免费档每天只有 20 次请求，一期日报不够用） |
| `[[llm.proxies]]` | OpenAI 兼容的反代：`id`、`base_url`（含 `/v1`）、`api_key_env`（不设置时不发送密钥）、`models`、`context_window`。`models` 的每一项可以只写编号，也可以写成 `{ id = …, reasoning = true, images = true }`，支持推理的模型按思考强度发送 `reasoning_effort`，`images = true` 的模型能收图片（视频的看图校对用它） |
| `llm.thinking_level` | 推理模型的思考强度：`minimal`、`low`、`medium`、`high`、`xhigh` |
| `llm.max_tokens`、`llm.timeout_ms`、`llm.max_retries` | 每次请求的输出上限、超时与重试 |
| `window_hours` | 时间窗，默认 24 小时；只给日期的源按东八区日期判断 |
| `max_headlines_per_run` | 一次分区编辑最多看多少条标题 |
| `desk_read_budget`、`editor_read_budget` | 每次运行最多细读几篇正文 |
| `max_turns`、`agent_timeout_minutes` | 分区编辑与主编一次运行的轮数上限与总时限 |
| `outer_keywords` | 外围源的预筛关键词；纯拉丁字母的词按整词匹配 |
| `news_value` | 分区编辑判断新闻价值的通用标准，逐条写 |
| `importance_scale` | 稿件重要性（1 到 5）的打分标尺，逐条写。默认先看对人的实际影响（伤亡、受灾、生计），再看涉事国家与人物的分量；环境污染与公共卫生问题按暴露人数打分；例行的会见与表态最多 3 分 |
| `[[desks]]` | 分区：`name`、`code`（稿件编号前缀）、`regions`、`ring`（`core` 或 `outer`）、`focus`、`rules`（本分区特有的选稿规则，可省略；外部视角的三类选稿规则就写在这里）、`keywords`（可省略：其他地区的主体源里标题提到这些词的条目也交给本分区，默认只给日本分区配了） |
| `[[boards]]` | 版面，按版次排列，第一个是要闻版：`name`、`duty`（分工）、`criteria`（选稿标准，逐条写）、`min_stories`、`max_stories`、`outer`（只收外部视角的稿件） |
| `[policy]` | 内容禁区：`rules`（逐条写进所有编辑的提示词，冲突时以此为准）、`exclude_keywords`（标题或摘要含这些词的条目采集时丢弃）、`exclude_domains`（检索公开信息时不采信的网站）。采集哪些源只由 `sources.json` 决定 |
| `[history]` | 避免雷同：`lookback_days`（参考前几天）、`drop_seen_items`（去掉前几期采集过的条目）、`similarity`（疑似旧闻的字面重合度阈值） |
| `[pipeline] steps` | 启用的步骤：`feature`、`ideology`、`copyedit` |
| `[feature]` | 深度报道：`topic`（指定议题，不写时自选）、`candidates`、`board`、`page`（排在第几版）、`byline`、`min_chars`、`max_chars`、`engines`（`items`、`news`、`wikipedia`）、`wikipedia_langs`、`news_market`、`search_budget`、`read_budget`、`model` |
| `[ideology]` | 编辑部理念：`statement`（办报理念）、`principles`、`priorities`、`avoid`；评论版的 `board`（版名）与 `page`（排在第几版）；本报评论的 `column`、`byline`、`min_chars`、`max_chars`；短评的 `short_commentaries`（篇数，0 表示不写，评论就排在头版底部）、`short_column`、`short_byline`、`short_min_chars`、`short_max_chars`；`editor_notes`（编者按条数）、`rerank_front`（是否重排要闻版）、`search_budget`、`read_budget`（动笔前查背景）、`cliches`（不许出现的车轱辘话，出现就退回）、`model` |
| `[copyedit]` | 语言编辑：`rules`（改稿要求）、`replace`（固定替换）、`concurrency`、`model` |
| `style_file`、`template_file` | 写作规范与 Typst 模板 |
| `[video]` | 视频：`programs`（`briefing`、`deep`）、`zhenzhen`（真真仓库，相对于本仓库）、`remote_env`（aya 自己的远程设置，见上文“远程工作目录”；不写时与真真共用目录，不清理）、`remote_dir`（远程工作目录下放每期素材与成片的目录）、`remote_concurrency`（同时登录远程机器的连接数）、`style_file`（播音稿规范）、`speech_backend`（`local` 或 `command`）、`speech_command`、`look`（两个节目共用的画面风格：`flat`、`diorama`、`brief`、`documentary`、`editorial`，写进分镜，重新出片时也用它；节目自己写了的优先）、`model`、`thinking_level` |
| `[video.briefing]` | 新闻简报：`program`（节目名）、`target_minutes`、`tolerance`、`max_scene_seconds`（一个画面每一步的配音上限：照片停七八秒就换，默认 8；文字卡一步超过 12 秒算静止画面）、`image_budget`（撰稿另找图的次数）、`commons_images`（编导的每个检索词从维基共享资源取几张资料照片，0 不用）、`footage_clips`（每条稿件最多取几段实拍，含维基共享资源的资料画面，0 不用）、`look`（这个节目的画面风格）、`max_turns`、`timeout_minutes`、`model` |
| `[video.deep]` | 深度报告：同上，另有 `outline_search_budget`、`outline_read_budget`（总编导）、`search_budget`、`read_budget`、`image_budget`、`chart_budget`、`preview_budget`（每部分的撰稿）、`commons_images`（每个检索词从维基共享资源取几张照片，0 不用）、`footage_clips`（全片最多取几段新闻实拍；没分到的部分另找一段资料画面）、`look`、`fact_check`（逐句核查） |

流水线各步都有 `max_turns`、`timeout_minutes`，以及可选的 `model`（不写时用主模型）。

`sources.json` 的每一项有 `id`、`name`、`region`、`ring`（`core` 或 `outer`）、`lang`、`kind` 与 `url`。`kind` 的取值：

- `rss`：RSS、Atom 或 RDF；
- `links`：抓网页里匹配 `link` 正则（POSIX ERE）的链接，以锚文字作标题。`follow` 匹配的分页先跟进一层，用于电子版的各个版面；
- `cctv`：央视新闻的 JSONP 接口。

地址里的 `{yyyymm}`、`{yyyy}`、`{mm}`、`{dd}` 按东八区的当天日期替换。

选源的原则、每个源的实测情况和不可用的源见 [research/来源调研.md](research/来源调研.md)。重新测源用 `python3 research/probe.py 列表文件`。

## 日志

运行日志同时写到标准错误和输出目录里的 `run.log`（追加），每行开头是距开始的秒数，方括号里是范围（哪个分区、哪一步）：

```
   21.1s [编辑部] 调用 view_article（article_id=A01）
   62.6s [编辑部] 第 3 轮：请求模型
  135.6s [编辑部] 第 3 轮：模型正在生成，过去 73 秒收到 99 段流式输出
  211.7s [编辑部] 调用 submit_stance（commentary=2 个字段，front=5 项，notes=3 项）
   67.0s 警告 [外部视角] read_article 出错：读取失败：HTTP 403。……
```

- 需要留意的记录标“警告”（工具出错、换备用模型、催交），失败的标“失败”（没有交稿、排版失败），可以直接 grep；
- 智能体每一轮开始、每次调用工具（参数写成“键=值”）、每一轮结束（耗时与词元）各一行；
- 一分钟没有新记录时写一行心跳，说明模型是在生成，还是没有动静（排队、思考或重试）。

日志写成“操作 + 处理者”：代码里只调用 `say`、`warn`、`alert`，用 `within` 加范围；记录交给 `Log` 里的处理者决定写到哪里（`src/Aya/Log.hs`），换处理者就能换去向，例如测试时收进内存。

## 产物

输出目录（默认 `out/<日期>`）下有：

- `collection.json`：采集到的全部新闻条目与各源的采集情况；
- `desks.json`：各分区的稿件、所用模型、问题记录与词元用量；
- `editor.json`：主编的编排；
- `edition.base.json`：主编交版后的基础信息；`edition.<步骤>.json`：流水线每一步之后的基础信息；`edition.json`：最终的基础信息（含配图）；
- `step.<步骤>.json`：流水线每一步的记录，例如深度报道的检索与细读记录、语言编辑的改稿清单与依据；
- `images/`：从原文网页取到的配图；
- `paper.json`、`paper.typ`：排版用的数据与 Typst 源码。图标在模板目录里，重新编译要放宽根目录：在 `out/<日期>/` 里运行 `typst compile --root ../.. paper.typ report.pdf`（模板默认到 `../../templates` 找图标；输出目录在别处时再加 `--input assets=/以根目录为起点的模板目录`）；
- `report.pdf`、`report.md`：报纸版与 Markdown 版；
- `research/`：深度报道、评论与视频细读过的网页全文（`<散列>.txt`）与索引 `index.json`，视频的深度报告做出处检查时用；
- `briefing.mp4`、`deep.mp4`：两个视频节目，各带字幕（`.srt`）、封面（`.jpg`）与章节（`.chapters.txt`）；
- `video/<节目>/`：分镜 `storyboard.json`、中间结果（简报的串联单，深度报告的提纲、材料表、图库、存疑句与核查结论）、真真的成片检查 `check.json`、时间线、出片记录与联络表 `sheet/`；`video/frontpage.png` 是头版图；
- `step.video.json`：视频的记录：各智能体的模型与词元、成片时长、配音与成片检查的结果、质量提示的条数与节奏指标（定稿时按估计时长、出片后按实际时长）；
- `run.log`：运行日志。
