# geopanel

> 面向**经济地理学**的 R 语言工具包：把"区域 — 技术 — 年份 — 数量"形式的专利申请数据，整理成区域×技术矩阵，并逐年或成面板地计算各类经济地理指标。

[![Version](https://img.shields.io/badge/version-0.2.0-0f766e)](DESCRIPTION)
[![License](https://img.shields.io/badge/license-MIT-blue)](LICENSE)
[![R](https://img.shields.io/badge/R-%E2%89%A5%204.1-276DC3)](https://www.r-project.org/)

geopanel 把繁琐的"按年构矩阵 → 算指标 → 堆面板"流程封装成一组命名一致的函数，
底层计算依赖 [EconGeo](https://github.com/PABalland/EconGeo) 与
[economiccomplexity](https://pacha.dev/economiccomplexity/)。支持的指标包括：
显示比较优势（RCA）、经济复杂度（KCI / TCI / Fitness）、技术关联度与关联密度、
多样化、普遍性、集中度（HHI、基尼）以及产业进入清单，并附带若干绘图函数。

---

## 目录

- [安装](#安装)
- [数据格式](#数据格式)
- [快速开始](#快速开始)
- [核心工作流](#核心工作流)
- [函数总览](#函数总览)
- [指标说明](#指标说明)
- [命名约定](#命名约定)
- [从 0.1.0 升级](#从-010-升级)
- [依赖](#依赖)
- [文档](#文档)
- [许可证](#许可证)

---

## 安装

本包尚未发布到 CRAN，从本地源码安装：

```r
# install.packages("devtools")
devtools::install_local("path/to/geopanel")

# 或在包目录内
devtools::install()
```

请先安装两个核心依赖（均在 CRAN）：

```r
install.packages(c("EconGeo", "economiccomplexity"))
# 若要使用 plot_rca()，还需：
install.packages("corrplot")
```

---

## 数据格式

所有函数的输入都源自一张**四列**的原始数据框（列顺序需为 `region`、`tec`、`year`、`num`）：

| region | tec    | year | num |
|--------|--------|------|-----|
| 北京市 | A01B   | 2010 | 12  |
| 北京市 | C03F   | 2010 | 5   |
| 广东省 | A01B   | 2011 | 30  |

- `region` 区域名称
- `tec` 技术分类号（如 IPC）
- `year` 年份（4 位）
- `num` 申请量

用 `regiontec()` 清洗后会得到标准数据框 `app_volume`，并自动追加三列：
`regionsum`（区域年申请量）、`tecsum`（技术年申请量）、`ntec`（区域当年技术种类数）。

> **清洗规则**：自动剔除数量/年份为 0、技术为 `"none"`、年份不足 4 位，以及区域为
> 「中国人民解放军」「其它」「海南省」「西藏自治区」的记录。

---

## 快速开始

```r
library(geopanel)

# 1. 清洗原始数据（取 IPC 前 4 位 = 小类）
av <- regiontec(raw_data, i = 4)

# 2. 单年指标
m   <- rca_year(av, 2010)             # 二值化 RCA 矩阵
kci <- kci_year(av, 2010)             # 区域复杂度
mix <- kci_year(av, c(2010, 2011))    # 两年合并计算

# 3. 面板（2010–2020 逐年堆叠）
cp  <- cpanel(av, 2010, 2020)         # 区域复杂性面板
dv  <- divpanel(av, 2010, 2020)       # 多样化面板
rd  <- rdpanel(av, 2010, 2020, m = "cosine")  # 关联密度面板

# 4. 通用面板生成器（等价于上面的 *panel）
g   <- make_panel(av, 2010, 2020, div_year)

# 5. 产业进入清单（相邻年份"新进入"的区域—技术）
el  <- entry_list2(rca_year(av, 2010), rca_year(av, 2011),
                   rca_year(av, 2012), cut = 0.1)

# 6. 可视化（需安装 corrplot）
plot_rca(av, 2010)
```

---

## 核心工作流

```
原始数据                清洗与构造              单年指标               面板
region·tec              ┌ regiontec()                                
year·num   ──────────►  │ （按 IPC 位数）  ──►  app_volume  ──►  rca_year()  ──►  *_year()  ──►  make_panel()  ──►  面板长表
                        └ regiontec_cut()        +汇总列          RCA 矩阵        各类指标       逐年堆叠           （含 year 列）
                          （按时间分组）
```

---

## 函数总览

包内共导出 **44** 个函数，按主题分为六族：

### A. 数据清洗
| 函数 | 说明 |
|------|------|
| `regiontec(mydata, i)` | 截取技术分类号前 `i` 位，清洗并追加汇总列 |
| `regiontec_cut(mydata, i)` | 把年份等分成 `i` 个时间段并合并申请量 |

### B. RCA 矩阵
| 函数 | 说明 |
|------|------|
| `rca_year(av, years, binary = TRUE)` | 区域×技术显示比较优势矩阵 |

### C. 经济复杂度
| 函数 | 说明 |
|------|------|
| `kci_year` / `tci_year` | 反射法：区域(KCI) / 技术(TCI) 复杂度 + 平均反射复杂度 |
| `fcc_year` / `fcp_year` | Fitness 法：区域 / 技术复杂度（取对数） |
| `entropy_year` | 区域香农熵指数 |
| `cpanel` / `ppanel` | 区域 / 技术复杂性面板 |

### D. 关联度与关联密度
| 函数 | 说明 |
|------|------|
| `rel_year` / `rel2_year` | 基于 RCA 共现的技术 / 区域关联度矩阵 |
| `rel_r_year` / `rel_t_year` | 基于数量共现的区域 / 技术接近性（长表） |
| `rd_year` / `rd_n_year` | 区域技术关联密度（RCA 共现 / 数量共现） |
| `rdav_year` / `rdexav_year` | 区域平均（无关）关联技术密度 |
| `rel_r_panel` `rel_t_panel` `rdpanel` `rd_n_panel` `rdavpanel` `rdexavpanel` | 对应面板 |

### E. 多样化与集中度
| 函数 | 说明 |
|------|------|
| `div_year` / `ubi_year` | 区域多样化指数 / 技术普遍性指数 |
| `r_hhi_year` / `t_hhi_year` | 区域 / 技术 HHI 集中度 |
| `r_gini_year` / `t_gini_year` | 区域 / 技术基尼系数 |
| `divpanel` `ubipanel` `r_hhipanel` `t_hhipanel` `r_ginipanel` `t_ginipanel` | 对应面板 |

### F. 进入清单 · 工具 · 可视化
| 函数 | 说明 |
|------|------|
| `entry_list_t` / `entry_list2` | 相邻时期"新进入"的区域—技术组合（`entry_list2` 支持自定义阈值 `cut`） |
| `make_panel` | 通用面板生成器（所有 `*panel` 的内核） |
| `rescale` | 数据线性归一化到指定区间 |
| `plot_rca` / `plot_rca_mini` / `plot_rca_mini2` | RCA 矩阵 corrplot / ggplot2 点阵图 |
| `net_to_sankey` | 网络边数据转 plotly 桑基图 |

---

## 指标说明

设 \(X_{rt}\) 为区域 \(r\) 在技术 \(t\) 上的申请量：

- **显示比较优势 RCA（Balassa）**：`RCA[r,t] = (X[r,t]/Σ_t X[r,t]) / (Σ_r X[r,t]/Σ X)`；二值化后 `RCA ≥ 1` 记为 1。
- **多样化 / 普遍性**：`div[r] = Σ_t M[r,t]`（区域掌握的技术种类数）；`ubi[t] = Σ_r M[r,t]`（技术被多少区域掌握）。
- **复杂度**：KCI/TCI 用反射法迭代（EconGeo）；Fitness 法用非线性迭代（economiccomplexity）。
- **关联密度**：`ω[r,t] = Σ_t' M[r,t']·φ[t,t'] / Σ_t' φ[t,t']`，其中 `φ` 为技术间关联度。
- **集中度**：HHI `= Σ_t s[r,t]²`；基尼系数衡量分布不均。
- **香农熵**：`H[r] = -Σ_t p[r,t]·ln p[r,t]`。

> 更直观的图文说明见 [`geopanel-说明文档.html`](geopanel-说明文档.html)。

---

## 命名约定

看后缀就能猜出函数用途：

| 形式 | 含义 |
|------|------|
| `*_year(av, years)` | 单年指标；`years` 传向量（如 `c(2010, 2015)`）即"多年合并" |
| `*panel(av, i, j)` | 第 `i` 到 `j` 年逐年计算并堆叠成面板 |
| `r_` / `t_` 前缀 | `r` = 区域(region) 维度，`t` = 技术(tec) 维度 |
| `m` 参数 | 关联度方法，传给 `EconGeo::relatedness()`（如 `"cosine"`） |

---

## 从 0.1.0 升级

0.2.0 合并了冗余函数，少数调用方式有变（其余函数名保持不变）：

| 旧写法（0.1.0） | 新写法（0.2.0） |
|------|------|
| `rca_year2(av, 2010, 2015)` | `rca_year(av, c(2010, 2015))` |
| `n_rca_year(av, 2010)` | `rca_year(av, 2010, binary = FALSE)` |
| `kci_year2(av, i, j)`（tci/fcc/fcp/entropy 同理） | `kci_year(av, c(i, j))` |
| `plot_rca2(av, i, j)` | `plot_rca(av, c(i, j), method = "square")` |

同时修复了 4 处 Bug：`rel2_year`（漏写 `m` 参数）、`fcp_year2`（误用未定义变量）、
`fcc_year`/`fcp_year`（去掉在新版 economiccomplexity 下报错的 `as("dgCMatrix")`）、
`rd_n_year`（改为传入关联度矩阵）。

---

## 依赖

**Imports（运行必需）**：EconGeo、economiccomplexity、dplyr、tidyr、tibble、reshape2、ggplot2、plotly
**Suggests（按需）**：corrplot（仅 `plot_rca()` 需要）
**要求**：R ≥ 4.1

---

## 文档

- 每个函数都有中文帮助：`?rca_year`、`?kci_year` 等
- 图文版总览：在浏览器打开 [`geopanel-说明文档.html`](geopanel-说明文档.html)

---

## 许可证

[MIT](LICENSE) © 2026 Wenbo Peng
