# 多样化与普遍性 -------------------------------------------------------------

#' 区域多样化指数
#'
#' 计算每个区域的多样化程度 [EconGeo::diversity()]（基于 RCA）。
#'
#' @inheritParams rca_year
#' @return 含 `region`、`diversity`、`year` 列的数据框。
#' @export
div_year <- function(app_volume, years) {
  mat <- .year_matrix(app_volume, years)
  EconGeo::diversity(mat, rca = TRUE) %>%
    data.frame(diversity = ., year = .year_label(years)) %>%
    tibble::rownames_to_column(var = "region")
}

#' 技术普遍性指数
#'
#' 计算每个技术的普遍性 [EconGeo::ubiquity()]（基于 RCA）。
#'
#' @inheritParams rca_year
#' @return 含 `tec`、`ubiquity`、`year` 列的数据框。
#' @export
ubi_year <- function(app_volume, years) {
  mat <- .year_matrix(app_volume, years)
  EconGeo::ubiquity(mat, rca = TRUE) %>%
    data.frame(ubiquity = ., year = .year_label(years)) %>%
    tibble::rownames_to_column(var = "tec")
}

#' 区域多样化指数面板
#' @inheritParams cpanel
#' @return 各年 [div_year()] 结果堆叠成的面板。
#' @export
divpanel <- function(app_volume, i, j) {
  make_panel(app_volume, i, j, div_year)
}

#' 技术普遍性指数面板
#' @inheritParams cpanel
#' @return 各年 [ubi_year()] 结果堆叠成的面板。
#' @export
ubipanel <- function(app_volume, i, j) {
  make_panel(app_volume, i, j, ubi_year)
}

# 集中度：HHI -----------------------------------------------------------------

#' 区域 HHI 指数
#'
#' 按区域计算赫芬达尔指数 [EconGeo::herfindahl()]。
#'
#' @inheritParams rca_year
#' @return 含 `region`、`hhi`、`year` 列的数据框。
#' @export
r_hhi_year <- function(app_volume, years) {
  mat <- rca_year(app_volume, years)
  EconGeo::herfindahl(mat) %>%
    data.frame(hhi = ., year = .year_label(years)) %>%
    tibble::rownames_to_column(var = "region")
}

#' 技术 HHI 指数
#'
#' 按技术计算赫芬达尔指数 [EconGeo::herfindahl()]（对 RCA 矩阵转置后计算）。
#'
#' @inheritParams rca_year
#' @return 含 `tec`、`hhi`、`year` 列的数据框。
#' @export
t_hhi_year <- function(app_volume, years) {
  mat <- rca_year(app_volume, years) %>% t()
  EconGeo::herfindahl(mat) %>%
    data.frame(hhi = ., year = .year_label(years)) %>%
    tibble::rownames_to_column(var = "tec")
}

#' 区域 HHI 面板
#' @inheritParams cpanel
#' @return 各年 [r_hhi_year()] 结果堆叠成的面板。
#' @export
r_hhipanel <- function(app_volume, i, j) {
  make_panel(app_volume, i, j, r_hhi_year)
}

#' 技术 HHI 面板
#' @inheritParams cpanel
#' @return 各年 [t_hhi_year()] 结果堆叠成的面板。
#' @export
t_hhipanel <- function(app_volume, i, j) {
  make_panel(app_volume, i, j, t_hhi_year)
}

# 集中度：基尼系数 -----------------------------------------------------------

#' 技术基尼系数
#'
#' 按技术计算基尼系数 [EconGeo::gini()]。
#'
#' @inheritParams rca_year
#' @return 含 `tec`、`gini`、`year` 列的数据框。
#' @export
t_gini_year <- function(app_volume, years) {
  mat <- rca_year(app_volume, years)
  EconGeo::gini(mat) %>%
    data.frame(year = .year_label(years)) %>%
    dplyr::rename(tec = Industry, gini = Gini)
}

#' 区域基尼系数
#'
#' 按区域计算基尼系数 [EconGeo::gini()]（对 RCA 矩阵转置后计算）。
#'
#' @inheritParams rca_year
#' @return 含 `region`、`gini`、`year` 列的数据框。
#' @export
r_gini_year <- function(app_volume, years) {
  mat <- rca_year(app_volume, years) %>% t()
  EconGeo::gini(mat) %>%
    data.frame(year = .year_label(years)) %>%
    dplyr::rename(region = Industry, gini = Gini)
}

#' 技术基尼系数面板
#' @inheritParams cpanel
#' @return 各年 [t_gini_year()] 结果堆叠成的面板。
#' @export
t_ginipanel <- function(app_volume, i, j) {
  make_panel(app_volume, i, j, t_gini_year)
}

#' 区域基尼系数面板
#' @inheritParams cpanel
#' @return 各年 [r_gini_year()] 结果堆叠成的面板。
#' @export
r_ginipanel <- function(app_volume, i, j) {
  make_panel(app_volume, i, j, r_gini_year)
}
