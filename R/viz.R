# 可视化 ---------------------------------------------------------------------

#' 对 RCA 矩阵按行列和重新排序（内部函数）
#'
#' 把行按行和、列按列和排序，便于在热力图/点阵图中呈现结构。
#'
#' @param rca_n RCA 矩阵。
#' @param row_desc 行是否按行和降序（`TRUE`）或升序（`FALSE`）。
#' @return 重新排序后的矩阵。
#' @keywords internal
.order_rca <- function(rca_n, row_desc = TRUE) {
  corr <- as.data.frame(rca_n)
  corr <- corr[order(rowSums(corr), decreasing = row_desc), , drop = FALSE]
  corr <- corr[, order(colSums(corr), decreasing = TRUE), drop = FALSE]
  as.matrix(corr)
}

#' 绘制 RCA 矩阵（corrplot）
#'
#' 把某年（或若干年合并）的二值化 RCA 矩阵按行列和排序后用
#' [corrplot::corrplot()] 绘制。取代旧版的 `plot_rca()` 与 `plot_rca2()`
#' （后者改为传入年份向量，并用 `method = "square"`）。
#'
#' 需要安装 \pkg{corrplot}。
#'
#' @inheritParams rca_year
#' @param method 传给 [corrplot::corrplot()] 的图形样式，如 `"circle"`、`"square"`。
#' @return 由 [corrplot::corrplot()] 隐式返回的矩阵（主要用于绘图副作用）。
#' @examples
#' \dontrun{
#' plot_rca(av, 2010)                              # 旧 plot_rca(av, 2010)
#' plot_rca(av, c(2010, 2015), method = "square")  # 旧 plot_rca2(av, 2010, 2015)
#' }
#' @export
plot_rca <- function(app_volume, years, method = "circle") {
  if (!requireNamespace("corrplot", quietly = TRUE)) {
    stop("plot_rca() 需要安装 'corrplot' 包：install.packages('corrplot')")
  }
  corr <- .order_rca(rca_year(app_volume, years), row_desc = TRUE)
  corrplot::corrplot(corr,
    method = method, mar = c(0, 0, 2, 0), tl.col = "black",
    order = "original", is.corr = FALSE,
    col = corrplot::COL2("RdBu", 200), cl.length = 10, cl.pos = "n",
    insig = "label_sig", pch.cex = 0.9, title = .year_label(years),
    pch.col = "green", type = "full"
  )
}

#' 绘制 RCA 点阵图（ggplot2，简版）
#'
#' 把 RCA 矩阵按区域多样性（行和）升序排列后，用 ggplot2 画成点阵图，
#' 只标出 RCA ≥ 1 的单元。隐藏坐标轴文字，适合展示整体结构。
#'
#' @inheritParams rca_year
#' @return 一个 ggplot 对象。
#' @export
plot_rca_mini <- function(app_volume, years) {
  corr <- .order_rca(rca_year(app_volume, years), row_desc = FALSE)
  df <- EconGeo::get_list(corr)
  colnames(df) <- c("Var1", "Var2", "value")
  ggplot2::ggplot(df, ggplot2::aes(x = Var2, y = Var1)) +
    ggplot2::geom_point(
      data = subset(df, value >= 1),
      ggplot2::aes(size = sqrt(value)),
      shape = 22, fill = "blue", colour = "blue", show.legend = FALSE
    ) +
    ggplot2::xlab("Tec") +
    ggplot2::ylab("Region") +
    ggplot2::scale_size_area(max_size = 0.5) +
    ggplot2::theme_minimal() +
    ggplot2::labs(title = .year_label(years)) +
    ggplot2::theme(
      axis.text.x = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_blank()
    )
}

#' 绘制 RCA 点阵图（按多样性/普遍性排序，带地区配色）
#'
#' 把 RCA 矩阵转成长表，区域按多样化 [div_year()] 升序、技术按普遍性
#' [ubi_year()] 降序排列，再按地区着色绘制点阵图。
#'
#' @note 本函数需要在调用环境中提供名为 `citycode` 的查找表（至少含 `name`
#'   与 `地区` 两列），用于把区域映射到地区分组。
#' @inheritParams rca_year
#' @return 一个 ggplot 对象。
#' @export
plot_rca_mini2 <- function(app_volume, years) {
  rca <- rca_year(app_volume, years) %>%
    EconGeo::get_list() %>%
    dplyr::left_join(citycode, by = c("Region" = "name")) %>%
    dplyr::rename(Var1 = Region, Var2 = Industry, value = Count)

  ubi <- ubi_year(app_volume, years)
  div <- div_year(app_volume, years)
  div <- div[order(div$diversity), ]
  ubi <- ubi[order(-ubi$ubiquity), ]

  rca$Var1 <- factor(rca$Var1, levels = div$region)
  rca$Var2 <- factor(rca$Var2, levels = ubi$tec)

  df <- tidyr::drop_na(rca)
  ggplot2::ggplot(df, ggplot2::aes(x = Var2, y = Var1)) +
    ggplot2::geom_point(
      data = subset(df, value >= 1),
      ggplot2::aes(shape = .data[["地区"]], color = .data[["地区"]]),
      size = 1, show.legend = TRUE
    ) +
    ggplot2::xlab("Tec") +
    ggplot2::ylab("Region") +
    ggplot2::theme_minimal() +
    ggplot2::labs(title = .year_label(years)) +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1, size = 8),
      axis.text.y = ggplot2::element_blank()
    )
}

#' 把网络边数据转成桑基图
#'
#' 输入一个三列的边数据框（源、目标、权重），自动编号节点并绘制 plotly 桑基图。
#' plotly 要求节点编号从 0 开始，本函数已处理。
#'
#' @param df 三列数据框：来源、目标、权重（列名不限，按位置读取）。
#' @return 一个 plotly 桑基图对象。
#' @export
net_to_sankey <- function(df) {
  names(df) <- c("source", "target", "value")
  node <- data.frame(label = unique(c(df$source, df$target)))
  node$node <- seq_len(nrow(node)) - 1 # 节点编号必须从 0 开始
  df <- df %>%
    dplyr::left_join(node, by = c("source" = "label")) %>%
    dplyr::left_join(node, by = c("target" = "label")) %>%
    dplyr::select(source = node.x, target = node.y, value)
  plotly::plot_ly(type = "sankey", link = df, node = node)
}
