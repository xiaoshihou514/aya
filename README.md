# aya（射命丸文）

射命丸文是幻想乡的鸦天狗记者，《文々。新聞》的主编。这个智能体每天抓取东亚、东南亚主流媒体的当日新闻，再从欧美、俄罗斯、南亚、中东、拉美、非洲等地的媒体里挑出与东亚有关的报道，整理成一期中文日报。

它是[白泽](https://github.com/xiaoshihou514/baize)（pi-ai 的 Haskell 迁移）与[陆吾](https://github.com/xiaoshihou514/luwu)（pi-agent-core 的 Haskell 迁移）的第一个使用者。作为使用者的感想见 [docs/使用感想.md](docs/使用感想.md)。

## 流程

1. **采集**（不经过模型）：并发抓取 `sources.json` 里的约 180 个源，包括 RSS、电子版版面、网页文章链接和央视的 JSONP 接口；只保留时间窗内的条目。外围源（东亚以外）的条目要先提到东亚才保留，关键词有多个语种，写在 `aya.json` 里。结果写进 `out/日期/collection.json`。
2. **分区编辑**：中国大陆、港澳台、日本、朝鲜半岛、东南亚、外部视角六个分区，各由一个陆吾智能体负责。它读本分区的标题，必要时用 `read_article` 细读正文，把同一事件的多家报道合并成稿件，最后用 `submit_stories` 提交。标题太多的分区会拆成几次运行。
3. **主编**：射命丸文本人读各分区的稿件，可用 `search_items` 检索全部条目（包括没通过预筛的外国报道）、用 `read_article` 核实，然后用 `publish_edition` 提交整期日报：头条、各分区栏目、外部视角和编者按。
4. **渲染**：程序按条目编号填入原标题和链接，生成 `out/日期/report.md`。模型不经手任何链接。

提交工具会校验条目编号，编号有误时以工具错误返回，模型改正后重交。主模型的产出不合格时（没有提交、条数太少、中文比例过低、超时），自动换备用模型重跑，换模型的经过记在日报末尾的“本期说明”里。

## 用法

需要 GHC 9.14.2（或 9.12.4）与 cabal 3.18。白泽和陆吾通过 Git 标签引入，见 `cabal.project`。

```sh
cabal build
cabal run aya -- smoke                      # 用一次工具调用检查模型接入
cabal run aya -- collect                    # 只采集
cabal run aya -- run                        # 采集并出报
cabal run aya -- run --collection out/2026-12-11/collection.json   # 复用采集结果
cabal run aya -- run --model gpt-5.6-luna --no-fallback             # 指定模型
cabal run aya -- run --desk 日本 --desk 东南亚                       # 只跑部分分区（调试用）
cabal run aya -- run --collection out/2026-12-11/collection.json \
                     --desks out/2026-12-11/desks.json             # 复用分区稿件，只重跑主编
```

一期日报大约需要 30 到 45 分钟：采集不到一分钟，七次分区编辑每次同时跑三个，最后一次主编。主模型超时会额外占用时间，熔断后剩下的步骤直接用备用模型。示例见 [docs/示例日报-2026-12-11.md](docs/示例日报-2026-12-11.md)。

## 配置

`aya.json`：

| 字段 | 含义 |
| --- | --- |
| `llm.baseUrl` | OpenAI 兼容服务的地址（含 `/v1`），默认是本机反代 `http://127.0.0.1:10100/v1` |
| `llm.apiKeyEnv` | 读取密钥的环境变量；不设置时用占位密钥 |
| `llm.primaryModel`、`llm.fallbackModel` | 主模型与备用模型，默认 `cursor/grok-4.7` 与 `gpt-5.6-luna` |
| `llm.maxTokens`、`llm.timeoutMs`、`llm.maxRetries` | 每次请求的输出上限、超时与重试 |
| `windowHours` | 时间窗，默认 24 小时；只给日期的源按东八区日期判断 |
| `maxHeadlinesPerRun` | 一次分区编辑最多看多少条标题 |
| `deskReadBudget`、`editorReadBudget` | 每次运行最多细读几篇正文 |
| `maxTurns`、`agentTimeoutMinutes` | 一次智能体运行的轮数上限与总时限 |
| `outerKeywords` | 外围源的预筛关键词；纯拉丁字母的词按整词匹配 |

`sources.json` 的每一项有 `id`、`name`、`region`、`ring`（`core` 或 `outer`）、`lang`、`kind` 与 `url`。`kind` 的取值：

- `rss`：RSS、Atom 或 RDF；
- `links`：抓网页里匹配 `link` 正则（POSIX ERE）的链接，以锚文字作标题。`follow` 匹配的分页先跟进一层，用于电子版的各个版面；
- `cctv`：央视新闻的 JSONP 接口。

地址里的 `{yyyymm}`、`{yyyy}`、`{mm}`、`{dd}` 按东八区的当天日期替换。

选源的原则、每个源的实测情况和不可用的源见 [research/来源调研.md](research/来源调研.md)。重新测源用 `python3 research/probe.py 列表文件`。

## 产物

`out/日期/` 下有：

- `collection.json`：采集结果；
- `desks.json`：各分区的稿件、所用模型、问题记录与词元用量；
- `editor.json`、`edition.json`：主编的结果；
- `report.md`：日报正文。
