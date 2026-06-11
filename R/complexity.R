# 经济复杂度 -----------------------------------------------------------------

#' 反射法：区域复杂度（KCI 与平均反射复杂度 MORC）
#'
#' 计算每个区域的知识复杂度指数 [EconGeo::kci()] 与平均反射复杂度
#' [EconGeo::morc()]（迭代 20 步）。取代旧版 `kci_year()` 与 `kci_year2()`，
#' 后者改为向 `years` 传入多个年份。
#'
#' @inheritParams rca_year
#' @return 含 `region`、`kci`、`morc`、`year` 列的数据框。
#' @examples
#' \dontrun{
#' kci_year(av, 2010)              # 旧 kci_year(av, 2010)
#' kci_year(av, c(2010, 2015))     # 旧 kci_year2(av, 2010, 2015)
#' }
#' @export
kci_year <- function(app_volume, years) {
  mat <- .year_matrix(app_volume, years)
  data.frame(
    kci = EconGeo::kci(mat, rca = TRUE),
    morc = EconGeo::morc(mat, rca = TRUE, steps = 20),
    year = .year_label(years)
  ) %>%
    tibble::rownames_to_column(var = "region")
}

#' 反射法：技术复杂度（TCI 与平均反射复杂度 MORT）
#'
#' 计算每个技术的技术复杂度指数 [EconGeo::tci()] 与平均反射复杂度
#' [EconGeo::mort()]（迭代 19 步）。取代旧版 `tci_year()` 与 `tci_year2()`。
#'
#' @inheritParams rca_year
#' @return 含 `tec`、`tci`、`mort`、`year` 列的数据框。
#' @export
tci_year <- function(app_volume, years) {
  mat <- .year_matrix(app_volume, years)
  data.frame(
    tci = EconGeo::tci(mat, rca = TRUE),
    mort = EconGeo::mort(mat, rca = TRUE, steps = 19),
    year = .year_label(years)
  ) %>%
    tibble::rownames_to_column(var = "tec")
}

#' Fitness 法：区域复杂度
#'
#' 用 [economiccomplexity::complexity_measures()] 的 fitness 法计算区域复杂度
#' （取对数）。取代旧版 `fcc_year()` 与 `fcc_year2()`。
#'
#' @inheritParams rca_year
#' @return 含 `region`、`fcc`、`year` 列的数据框。
#' @export
fcc_year <- function(app_volume, years) {
  rca_year(app_volume, years) %>%
    economiccomplexity::complexity_measures(method = "fitness") %>%
    .$complexity_index_country %>%
    data.frame(fcc = log(.), year = .year_label(years)) %>%
    tibble::rownames_to_column(var = "region")
}

#' Fitness 法：技术复杂度
#'
#' 用 [economiccomplexity::complexity_measures()] 的 fitness 法计算技术复杂度
#' （取对数）。取代旧版 `fcp_year()` 与 `fcp_year2()`
#' （旧 `fcp_year2()` 误用了未定义的 `app_volume_year`，本函数已修正）。
#'
#' @inheritParams rca_year
#' @return 含 `tec`、`fcp`、`year` 列的数据框。
#' @export
fcp_year <- function(app_volume, years) {
  rca_year(app_volume, years) %>%
    economiccomplexity::complexity_measures(method = "fitness") %>%
    .$complexity_index_product %>%
    data.frame(fcp = log(.), year = .year_label(years)) %>%
    tibble::rownames_to_column(var = "tec")
}

#' 香农熵指数（区域）
#'
#' 计算每个区域的香农熵 [EconGeo::entropy()]。取代旧版 `entropy_year()` 与
#' `entropy2_year()`。
#'
#' @inheritParams rca_year
#' @return 含 `region`、`entropy`、`year` 列的数据框。
#' @export
entropy_year <- function(app_volume, years) {
  mat <- .year_matrix(app_volume, years)
  data.frame(entropy = EconGeo::entropy(mat), year = .year_label(years)) %>%
    tibble::rownames_to_column(var = "region")
}

# 复杂度面板 -----------------------------------------------------------------

#' 区域复杂性面板（合并 Fitness 与 KCI/MORC）
#'
#' 逐年计算 [fcc_year()] 与 [kci_year()] 并按 `region`、`year` 合并，再堆叠成面板。
#'
#' @param app_volume 清洗后的数据框。
#' @param i,j 面板的起止年份（闭区间）。
#' @return 含 `region`、`fcc`、`kci`、`morc`、`year` 列的面板数据框。
#' @export
cpanel <- function(app_volume, i, j) {
  make_panel(app_volume, i, j, function(av, y) {
    dplyr::full_join(fcc_year(av, y), kci_year(av, y), by = c("region", "year"))
  })
}

#' 技术复杂性面板（合并 Fitness 与 TCI/MORT）
#'
#' 逐年计算 [fcp_year()] 与 [tci_year()] 并按 `tec`、`year` 合并，再堆叠成面板。
#'
#' @inheritParams cpanel
#' @return 含 `tec`、`fcp`、`tci`、`mort`、`year` 列的面板数据框。
#' @export
ppanel <- function(app_volume, i, j) {
  make_panel(app_volume, i, j, function(av, y) {
    dplyr::full_join(fcp_year(av, y), tci_year(av, y), by = c("tec", "year"))
  })
}
