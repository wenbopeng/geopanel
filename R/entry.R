# 产业进入清单 ---------------------------------------------------------------

#' 计算进入清单（内部函数）
#'
#' 把多个相邻时期的 RCA 矩阵对齐到统一的行列空间后，逐对相邻矩阵相减，
#' 得到"由无到有"的进入记录。`drop` 用于在上一期矩阵中把"已经具备优势"的
#' 单元标记为 `NA`，从而不计入进入。
#'
#' @param mats 各时期 RCA 矩阵组成的列表（按时间先后排列）。
#' @param drop 一个返回逻辑矩阵的函数，标记上一期中需剔除的单元。
#' @return 含 `region`、`industry`、`entry`、`period` 列的长表数据框。
#' @keywords internal
.entry_list_core <- function(mats, drop) {
  num_mats <- length(mats)
  cols <- sort(unique(unlist(lapply(mats, colnames))))
  rows <- sort(unique(unlist(lapply(mats, rownames))))
  unimat <- array(0,
    dim = c(length(rows), length(cols)),
    dimnames = list(rows, cols)
  )
  # 把单个矩阵对齐到统一的行列空间（缺失处补 0）
  align <- function(bim) {
    out <- unimat
    col <- colnames(out)[colnames(out) %in% colnames(bim)]
    row <- rownames(out)[rownames(out) %in% rownames(bim)]
    out[row, col] <- bim[row, col]
    out
  }
  entries <- list()
  period <- 2
  for (k in seq(2, num_mats)) {
    bim1 <- align(mats[[k - 1]])
    bim2 <- align(mats[[k]])
    bim1[drop(bim1)] <- NA # 上一期已具备优势的单元不计入进入
    entry <- EconGeo::get_list(bim2 - bim1)
    colnames(entry) <- c("region", "industry", "entry")
    entry$period <- period
    entries[[period]] <- entry
    period <- period + 1
  }
  do.call(rbind, entries)
}

#' 二值化进入清单（RCA = 1 阈值）
#'
#' 输入若干按时间排列的二值化 RCA 矩阵，识别相邻时期"新进入"的区域—技术
#' 组合。上一期中 RCA 已等于 1 的单元不计入。
#'
#' @param ... 各时期的二值化 RCA 矩阵（如 [rca_year()] 的结果），按时间先后传入。
#' @return 含 `region`、`industry`、`entry`、`period` 列的长表数据框。
#' @seealso [entry_list2()] 支持自定义阈值。
#' @export
entry_list_t <- function(...) {
  .entry_list_core(list(...), function(b) b == 1)
}

#' 自定义阈值进入清单
#'
#' 与 [entry_list_t()] 类似，但允许用 `cut` 自定义"已具备优势"的阈值：
#' 上一期中大于 `cut` 的单元被剔除，不计入进入。对二值矩阵取 `0 < cut < 1`
#' 时等价于 [entry_list_t()]。
#'
#' @param ... 各时期的 RCA 矩阵，按时间先后传入。
#' @param cut 阈值，默认 `0.1`。
#' @return 含 `region`、`industry`、`entry`、`period` 列的长表数据框。
#' @export
entry_list2 <- function(..., cut = 0.1) {
  .entry_list_core(list(...), function(b) b > cut)
}
