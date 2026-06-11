net_to_sankey <- function(df) {
  require(tidyverse)
  names(df) <- c("source","target","value")
  node <- c(df$source,df$target) |>
    unique() |>
    data.frame(label = _)
  #----此处非常重要, plotly的点必须从0开始----
  node$node <- c(0:(nrow(node)-1))#保证点的编号从0开始
  #----将点的编号和边数据做匹配----
  df <- df |>
    left_join(node,by=c("source"="label")) |> #匹配source
    left_join(node,by=c("target"="label")) |> #匹配target
    select(source=node.x,target=node.y,value) #获得带有点编号的边数据
  #----绘制桑基图----
  plotly::plot_ly(type = "sankey",
                  # arrangement = "snap",
                  link = df,
                  node = node)
}
