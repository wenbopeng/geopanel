# 原始数据清洗 ---------------------------------------------------------------

#' 清洗原始数据（内部函数）
#'
#' 向下填充空值，并剔除无效记录（数量或年份为 0、技术为 `"none"`、
#' 年份位数不足、以及军队/其它/海南/西藏等不纳入分析的区域）。
#'
#' @param mydata 含 `region`、`tec`、`year`、`num` 四列（且按此顺序）的数据框。
#' @return 清洗后的数据框。
#' @keywords internal
.clean_raw <- function(mydata) {
  mydata$year <- as.integer(mydata$year)
  mydata$num <- as.integer(mydata$num)
  # 空值向下填充为上方数据，再过滤掉不需要的行
  app_volume <- tidyr::fill(mydata, c(1, 2, 3, 4)) %>%
    dplyr::filter(num != 0) %>%
    dplyr::filter(year != 0) %>%
    dplyr::filter(tec != "none") %>%
    dplyr::filter(nchar(year) > 3) %>%
    dplyr::filter(region != "中国人民解放军") %>%
    dplyr::filter(region != "其它") %>%
    dplyr::filter(!(region %in% c("海南省", "西藏自治区")))
  app_volume$num <- as.integer(app_volume$num)
  app_volume <- dplyr::filter(app_volume, num > 0)
  app_volume$year <- as.integer(app_volume$year)
  app_volume
}

#' 追加区域/技术汇总列（内部函数）
#'
#' 为清洗后的数据补上三列：区域年申请量 `regionsum`、技术年申请量
#' `tecsum`、以及区域当年拥有的技术种类数 `ntec`。
#'
#' @param app_volume 清洗后的数据框。
#' @return 追加了 `regionsum`、`tecsum`、`ntec` 三列的数据框。
#' @keywords internal
.add_aggregates <- function(app_volume) {
  # 技术年申请量
  tecsum <- app_volume %>%
    dplyr::group_by(tec, year) %>%
    dplyr::summarise(tecsum = sum(num), .groups = "drop")
  # 区域年申请量
  regionsum <- app_volume %>%
    dplyr::group_by(region, year) %>%
    dplyr::summarise(regionsum = sum(num), .groups = "drop")
  # 区域当年技术种类数量
  ntec <- app_volume %>%
    dplyr::group_by(region, year) %>%
    dplyr::mutate(ntec = dplyr::n())
  app_volume %>%
    dplyr::left_join(regionsum, by = c("region", "year")) %>%
    dplyr::left_join(tecsum, by = c("tec", "year")) %>%
    dplyr::left_join(ntec, by = names(app_volume))
}

#' 清洗原始数据并按 IPC 位数提取技术分类
#'
#' 按给定位数截取技术分类号（如 IPC 小类），完成清洗，并追加区域/技术
#' 汇总列，得到后续所有 `*_year()` 函数使用的标准数据框 `app_volume`。
#'
#' @param mydata 含 `region`、`tec`、`year`、`num` 四列（且按此顺序）的原始数据框。
#' @param i 截取技术分类号的位数，例如 `4` 表示取 IPC 前 4 位（小类）。
#' @return 清洗后并含 `regionsum`、`tecsum`、`ntec` 列的数据框。
#' @seealso [regiontec_cut()] 用于按时间分组而非截取技术位数的场景。
#' @export
regiontec <- function(mydata, i) {
  # 提取技术分类号前 i 位（如 IPC 小类）
  mydata$tec <- substr(mydata$tec, 1, i)
  app_volume <- .clean_raw(mydata)
  .add_aggregates(app_volume)
}

#' 清洗原始数据并按时间分组
#'
#' 与 [regiontec()] 类似，但不截取技术位数，而是把年份等分成 `i` 个时间段
#' （编号 `1:i`），把同一时段的申请量合并后再追加汇总列。适用于把逐年数据
#' 聚合成若干时间窗口的场景。
#'
#' @param mydata 含 `region`、`tec`、`year`、`num` 四列（且按此顺序）的原始数据框。
#' @param i 把年份等分成的时间段数量。结果中的 `year` 列取值为 `1:i`。
#' @return 清洗、按时段合并并含 `regionsum`、`tecsum`、`ntec` 列的数据框。
#' @seealso [regiontec()]
#' @export
regiontec_cut <- function(mydata, i) {
  app_volume <- .clean_raw(mydata)
  # 把年份等分为 i 个时间段，并合并同一时段的申请量
  app_volume <- app_volume %>%
    dplyr::mutate(year_c = cut(year, i,
      labels = c(1:i),
      right = FALSE, include.lowest = TRUE
    )) %>%
    dplyr::select(region, tec, year = year_c, num) %>%
    dplyr::group_by(region, tec, year) %>%
    dplyr::summarise(num = sum(num), .groups = "drop")
  app_volume$year <- as.integer(app_volume$year)
  .add_aggregates(app_volume)
}
