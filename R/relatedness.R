# 技术/区域关联度 -------------------------------------------------------------

#' 基于数量共现的关联度矩阵（内部函数）
#'
#' 取某年的区域×技术数量矩阵，（可选转置后）计算共现矩阵
#' [EconGeo::co_occurrence()]，再求关联度 [EconGeo::relatedness()]。
#' `transpose = FALSE` 得到区域间关联度，`transpose = TRUE` 得到技术间关联度。
#'
#' @param app_volume 清洗后的数据框。
#' @param i 单一年份。
#' @param m 关联度方法，传给 [EconGeo::relatedness()] 的 `method`。
#' @param transpose 是否先转置矩阵（`TRUE` 求技术间关联度）。
#' @return 关联度矩阵。
#' @keywords internal
.rel_count_matrix <- function(app_volume, i, m, transpose = FALSE) {
  mat <- .year_matrix(app_volume, i)
  if (transpose) mat <- t(mat)
  mat %>%
    EconGeo::co_occurrence() %>%
    EconGeo::relatedness(method = m)
}

#' 二模网络技术关联度（基于 RCA 共现）
#'
#' 由二值化 RCA 矩阵转置后求技术间共现与关联度，返回技术×技术关联度矩阵。
#'
#' @param app_volume 清洗后的数据框。
#' @param i 单一年份。
#' @param m 关联度方法，传给 [EconGeo::relatedness()] 的 `method`。
#' @return 技术×技术关联度矩阵。
#' @export
rel_year <- function(app_volume, i, m) {
  rca_year(app_volume, i) %>%
    t() %>%
    EconGeo::co_occurrence() %>%
    EconGeo::relatedness(method = m)
}

#' 二模网络区域关联度（基于 RCA 共现）
#'
#' 由二值化 RCA 矩阵直接求区域间共现与关联度，返回区域×区域关联度矩阵。
#' （旧版此函数漏写了 `m` 参数，调用必然报错，现已补上。）
#'
#' @inheritParams rel_year
#' @return 区域×区域关联度矩阵。
#' @export
rel2_year <- function(app_volume, i, m) {
  rca_year(app_volume, i) %>%
    EconGeo::co_occurrence() %>%
    EconGeo::relatedness(method = m)
}

#' 基于数量共现的区域接近性（长表）
#'
#' 返回区域两两接近性的长表，含 `year` 列，便于堆叠成面板。
#'
#' @inheritParams rel_year
#' @return 含 `Var1`、`Var2`、`value`、`year` 列的长表数据框。
#' @export
rel_r_year <- function(app_volume, i, m) {
  .rel_count_matrix(app_volume, i, m, transpose = FALSE) %>%
    reshape2::melt() %>%
    dplyr::mutate(year = i)
}

#' 基于数量共现的技术接近性（长表）
#'
#' 返回技术两两接近性的长表，含 `year` 列，便于堆叠成面板。
#'
#' @inheritParams rel_year
#' @return 含 `Var1`、`Var2`、`value`、`year` 列的长表数据框。
#' @export
rel_t_year <- function(app_volume, i, m) {
  .rel_count_matrix(app_volume, i, m, transpose = TRUE) %>%
    reshape2::melt() %>%
    dplyr::mutate(year = i)
}

#' 区域接近性面板
#' @inheritParams make_panel
#' @param m 关联度方法。
#' @return 各年 [rel_r_year()] 结果堆叠成的长表面板。
#' @export
rel_r_panel <- function(app_volume, i, j, m) {
  make_panel(app_volume, i, j, rel_r_year, m)
}

#' 技术接近性面板
#' @inheritParams make_panel
#' @param m 关联度方法。
#' @return 各年 [rel_t_year()] 结果堆叠成的长表面板。
#' @export
rel_t_panel <- function(app_volume, i, j, m) {
  make_panel(app_volume, i, j, rel_t_year, m)
}

# 区域技术关联密度 -----------------------------------------------------------

#' 区域技术关联密度（基于 RCA 共现关联度）
#'
#' 用二值化 RCA 矩阵与 [rel_year()] 给出的技术关联度，计算
#' [EconGeo::relatedness_density()]。
#'
#' @inheritParams rel_year
#' @return 含 `region`、`tec`、`density`、`year` 列的长表数据框。
#' @export
rd_year <- function(app_volume, i, m) {
  mat <- rca_year(app_volume, i)
  rel <- rel_year(app_volume, i, m)
  EconGeo::relatedness_density(mat, rel) %>%
    EconGeo::get_list() %>%
    data.frame(year = i) %>%
    dplyr::rename(region = Region, tec = Industry, density = Count)
}

#' 区域技术关联密度（基于数量共现关联度）
#'
#' 与 [rd_year()] 类似，但技术关联度来自数量共现矩阵
#' （[rel_t_year()] 同源）。旧版此处误把长表传入 [EconGeo::relatedness_density()]，
#' 本函数改为传入关联度矩阵。
#'
#' @inheritParams rel_year
#' @return 含 `region`、`tec`、`density`、`year` 列的长表数据框。
#' @export
rd_n_year <- function(app_volume, i, m) {
  mat <- rca_year(app_volume, i)
  rel <- .rel_count_matrix(app_volume, i, m, transpose = TRUE)
  EconGeo::relatedness_density(mat, rel) %>%
    EconGeo::get_list() %>%
    data.frame(year = i) %>%
    dplyr::rename(region = Region, tec = Industry, density = Count)
}

#' 区域技术关联密度面板（基于 RCA 共现）
#' @inheritParams make_panel
#' @param m 关联度方法。
#' @return 各年 [rd_year()] 结果堆叠成的面板。
#' @export
rdpanel <- function(app_volume, i, j, m) {
  make_panel(app_volume, i, j, rd_year, m)
}

#' 区域技术关联密度面板（基于数量共现）
#' @inheritParams make_panel
#' @param m 关联度方法。
#' @return 各年 [rd_n_year()] 结果堆叠成的面板。
#' @export
rd_n_panel <- function(app_volume, i, j, m) {
  make_panel(app_volume, i, j, rd_n_year, m)
}

# 区域平均（无关）关联密度 ---------------------------------------------------

#' 区域平均关联技术密度
#'
#' 计算每个区域的平均内部关联密度 [EconGeo::relatedness_density_int_avg()]。
#'
#' @inheritParams rel_year
#' @return 含 `region`、`rdav`、`year` 列的数据框。
#' @export
rdav_year <- function(app_volume, i, m) {
  mat <- rca_year(app_volume, i)
  rel <- rel_year(app_volume, i, m)
  EconGeo::relatedness_density_int_avg(mat, rel) %>%
    data.frame(rdav = ., year = i) %>%
    tibble::rownames_to_column(var = "region")
}

#' 区域平均无关技术密度
#'
#' 计算每个区域的平均外部（无关）关联密度
#' [EconGeo::relatedness_density_ext_avg()]。
#'
#' @inheritParams rel_year
#' @return 含 `region`、`rdav`、`year` 列的数据框。
#' @export
rdexav_year <- function(app_volume, i, m) {
  mat <- rca_year(app_volume, i)
  rel <- rel_year(app_volume, i, m)
  EconGeo::relatedness_density_ext_avg(mat, rel) %>%
    data.frame(rdav = ., year = i) %>%
    tibble::rownames_to_column(var = "region")
}

#' 区域平均关联技术密度面板
#' @inheritParams make_panel
#' @param m 关联度方法。
#' @return 各年 [rdav_year()] 结果堆叠成的面板。
#' @export
rdavpanel <- function(app_volume, i, j, m) {
  make_panel(app_volume, i, j, rdav_year, m)
}

#' 区域平均无关技术密度面板
#' @inheritParams make_panel
#' @param m 关联度方法。
#' @return 各年 [rdexav_year()] 结果堆叠成的面板。
#' @export
rdexavpanel <- function(app_volume, i, j, m) {
  make_panel(app_volume, i, j, rdexav_year, m)
}
