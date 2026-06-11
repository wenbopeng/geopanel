# 内部工具函数 ---------------------------------------------------------------

#' 由清洗后的数据构建区域×技术矩阵（内部函数）
#'
#' 按给定年份筛选数据，对每个区域—技术组合求 `num` 之和，再用
#' [EconGeo::get_matrix()] 转成以区域为行、技术为列的矩阵。
#'
#' @param app_volume 由 [regiontec()] / [regiontec_cut()] 得到的数据框，
#'   至少包含 `region`、`tec`、`year`、`num` 四列。
#' @param years 年份向量。长度为 1 时取单一年份；长度大于 1 时把这些年份
#'   的数据合并（合并申请量）后再构矩阵。
#' @return 一个数值矩阵（行=区域，列=技术）。
#' @keywords internal
.year_matrix <- function(app_volume, years) {
  app_volume %>%
    dplyr::filter(year %in% years) %>%
    dplyr::group_by(region, tec) %>%
    dplyr::summarise(sum = sum(num), .groups = "drop") %>%
    as.data.frame() %>%
    EconGeo::get_matrix()
}

#' 生成年份标签（内部函数）
#'
#' 单一年份返回该年份本身；多个年份用 `-` 连接，例如 `c(2010, 2015)` 得到
#' `"2010-2015"`，作为结果中 `year` 列的取值。
#'
#' @param years 年份向量。
#' @return 长度为 1 的标签（数值或字符）。
#' @keywords internal
.year_label <- function(years) {
  if (length(years) == 1L) years else paste(years, collapse = "-")
}

# 对外工具函数 ---------------------------------------------------------------

#' 把逐年计算结果堆叠成面板
#'
#' 对 `i` 到 `j` 的每一年调用 `FUN(app_volume, 年份, ...)`，再把各年结果
#' 按行拼接（`rbind`）成一张长表。本包中所有 `*panel()` 函数都是它的薄封装。
#'
#' @param app_volume 清洗后的数据框。
#' @param i,j 面板的起止年份（闭区间）。
#' @param FUN 一个 `*_year()` 风格的函数，签名为 `function(app_volume, year, ...)`。
#' @param ... 透传给 `FUN` 的其他参数（例如关联度方法 `m`）。
#' @return 把各年结果按行堆叠得到的数据框。
#' @examples
#' \dontrun{
#' # 等价于 divpanel(av, 2000, 2010)
#' make_panel(av, 2000, 2010, div_year)
#' }
#' @export
make_panel <- function(app_volume, i, j, FUN, ...) {
  out <- lapply(i:j, function(y) FUN(app_volume, y, ...))
  do.call(rbind, out)
}

#' 数据归一化（线性缩放到指定区间）
#'
#' 把数值向量线性缩放到 `[a, b]`。`type = "pos"` 保持原方向（最小值映射到
#' `a`），`type = "neg"` 反向（最大值映射到 `a`）。计算时忽略 `NA`。
#'
#' @param x 数值向量。
#' @param type `"pos"`（正向，默认）或 `"neg"`（反向）。
#' @param a,b 目标区间的下、上界，默认 `0` 与 `1`。
#' @return 缩放后的数值向量。
#' @examples
#' rescale(c(1, 5, 10))
#' rescale(c(1, 5, 10), type = "neg")
#' @export
rescale <- function(x, type = "pos", a = 0, b = 1) {
  rng <- range(x, na.rm = TRUE)
  switch(type,
    "pos" = (b - a) * (x - rng[1]) / (rng[2] - rng[1]) + a,
    "neg" = (b - a) * (rng[2] - x) / (rng[2] - rng[1]) + a
  )
}
