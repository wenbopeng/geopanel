#' geopanel: 经济地理面板数据计算工具
#'
#' geopanel 用于把"区域—技术—年份—数量"形式的（如专利申请）原始数据，
#' 整理成区域×技术矩阵，并逐年或成面板地计算经济地理常用指标：
#' 显示比较优势（RCA）、经济复杂度（KCI/TCI/Fitness）、技术关联度与关联密度、
#' 多样化、普遍性、集中度（HHI、基尼）以及产业进入清单，并附带若干绘图函数。
#'
#' 底层计算依赖 \pkg{EconGeo} 与 \pkg{economiccomplexity}。
#'
#' @section 典型流程:
#' \enumerate{
#'   \item 用 [regiontec()] 或 [regiontec_cut()] 清洗原始数据，得到 `app_volume`；
#'   \item 用 [rca_year()] 等 `*_year()` 函数计算某一年（或若干年合并）的指标；
#'   \item 用 [make_panel()] 或各 `*panel()` 包装函数把逐年结果堆叠成面板。
#' }
#'
#' @keywords internal
#' @import dplyr
#' @importFrom tidyr fill drop_na
#' @importFrom tibble rownames_to_column
#' @importFrom reshape2 melt
"_PACKAGE"

# 这些是在 dplyr/ggplot2 等非标准计算（NSE）中按列名直接引用的符号，
# 在此声明以避免 R CMD check 的 "no visible binding" 提示。
utils::globalVariables(c(
  ".", "region", "tec", "year", "num", "year_c", "sum",
  "regionsum", "tecsum", "ntec",
  "value", "Var1", "Var2",
  "diversity", "ubiquity", "density", "entry", "period",
  "Region", "Industry", "Count", "Gini",
  "complexity_index_country", "complexity_index_product",
  "citycode", "name", "node", "node.x", "node.y", "label",
  "source", "target"
))
