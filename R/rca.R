# 区域—技术 RCA 矩阵 ---------------------------------------------------------

#' 计算某年（或若干年合并）的区域—技术 RCA 矩阵
#'
#' 取指定年份的数据构建区域×技术矩阵，再用 [EconGeo::rca()] 计算显示比较
#' 优势（RCA）。`binary = TRUE` 时返回二值化矩阵（RCA ≥ 1 记为 1，否则 0），
#' 即区域—技术的二模网络。
#'
#' 本函数取代了旧版的 `rca_year()`、`rca_year2()`（改为传入年份向量）和
#' `n_rca_year()`（改为 `binary = FALSE`）。
#'
#' @param app_volume 由 [regiontec()] 等得到的数据框。
#' @param years 年份，长度为 1 表示单年，长度大于 1 表示把这些年合并。
#' @param binary 是否对 RCA 矩阵二值化，默认 `TRUE`。
#' @return RCA 矩阵（行=区域，列=技术）。
#' @examples
#' \dontrun{
#' rca_year(av, 2010)                  # 旧 rca_year(av, 2010)
#' rca_year(av, c(2010, 2015))         # 旧 rca_year2(av, 2010, 2015)
#' rca_year(av, 2010, binary = FALSE)  # 旧 n_rca_year(av, 2010)
#' }
#' @export
rca_year <- function(app_volume, years, binary = TRUE) {
  mat <- .year_matrix(app_volume, years)
  EconGeo::rca(mat, binary = binary)
}
