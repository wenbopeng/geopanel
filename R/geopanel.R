# Hello, world!
#
# This is an example function named 'hello'
# which prints 'Hello, world!'.
#
# You can learn more about package authoring with RStudio at:
#
#   http://r-pkgs.had.co.nz/
#
# Some useful keyboard shortcuts for package authoring:
#
#   Install Package:           'Ctrl + Shift + B'
#   Check Package:             'Ctrl + Shift + E'
#   Test Package:              'Ctrl + Shift + T'



#----原始数据清洗----

regiontec <- function(mydata,i){
  mydata$year <- as.integer(mydata$year)
  mydata$num <- as.integer(mydata$num)
  #提取小类IPC,如果是分析专利分类号则应该开启本行
  mydata$tec <- mydata$tec %>% substr(1,i)
  # 空值填充为上方数据，过滤掉不需要的行
  app_volume <- fill(mydata,c(1,2,3,4)) %>% #空值填充为上方数据
    filter(num != 0) %>%
    filter(year !=0) %>%
    filter(tec != "none") %>%
    filter(nchar(year) >3 ) %>%
    filter(region != "中国人民解放军") %>%
    filter(region != "其它") %>%
    filter(!(region %in% c("海南省","西藏自治区")))
  # 横线替换成小数点，便于数值比较，过滤掉重复的边
  # app_volume$tec <- sub("-",".",app_volume$tec) %>% as.double(app_volume$tec)
  app_volume$num <- as.integer(app_volume$num)
  app_volume <- filter(app_volume,num > 0)
  app_volume$year <- as.integer(app_volume$year)
  #技术年申请量
  tecsum <- app_volume %>% group_by(tec,year) %>% dplyr::summarise(tecsum = sum(num),.groups = "drop")
  #区域年申请量
  regionsum <- app_volume %>% group_by(region,year) %>%  dplyr::summarise(regionsum=sum(num),.groups = "drop")
  #区域技术种类数量
  ntec <- app_volume %>% group_by(region,year) %>% mutate(ntec=n())
  #合并
  app_volume <- app_volume %>%
    left_join(regionsum) %>%
    left_join(tecsum) %>%
    left_join(ntec)
  return(app_volume)
}



regiontec_cut <- function(mydata,i){
  mydata$year <- as.integer(mydata$year)
  mydata$num <- as.integer(mydata$num)
  #----提取小类IPC,如果是分析专利分类号则应该开启本行
  # mydata$tec <- mydata$tec %>% substr(1,4)
  # 空值填充为上方数据，过滤掉不需要的行
  app_volume <- fill(mydata,c(1,2,3,4)) %>% #空值填充为上方数据
    filter(num != 0) %>%
    filter(year !=0) %>%
    filter(tec != "none") %>%
    filter(nchar(year) >3 ) %>%
    filter(region != "中国人民解放军") %>%
    filter(region != "其它") %>%
    filter(!(region %in% c("海南省","西藏自治区")))
  # 横线替换成小数点，便于数值比较，过滤掉重复的边
  # app_volume$tec <- sub("-",".",app_volume$tec) %>% as.double(app_volume$tec)
  app_volume$num <- as.integer(app_volume$num)
  app_volume <- filter(app_volume,num > 0)
  #----时间分组
  app_volume <- app_volume %>%
    mutate(year_c=cut(year,i,
                      labels = c(1:i),
                      right = F,include.lowest = T)) %>%
    select(region,tec,year=year_c,num) %>%
    group_by(region,tec,year) %>%
    summarise(num=sum(num))
  app_volume$year <- as.integer(app_volume$year)
  #技术年申请量
  tecsum <- app_volume %>% group_by(tec,year) %>% dplyr::summarise(tecsum = sum(num),.groups = "drop")
  #区域年申请量
  regionsum <- app_volume %>% group_by(region,year) %>%  dplyr::summarise(regionsum=sum(num),.groups = "drop")
  #区域技术种类数量
  ntec <- app_volume %>% group_by(region,year) %>% mutate(ntec=n())
  #合并
  app_volume <- app_volume %>%
    left_join(regionsum) %>%
    left_join(tecsum) %>%
    left_join(ntec)
  return(app_volume)
}


#----反射法计算分年区域复杂度-通过列表筛选计算----

# 先根据输入年份提取list之后，再计算相应年度的MORc

kci_year <- function(app_volume,i){
  app_volume_year <- filter(app_volume,year == i )
  region_tec_sum <- group_by(app_volume_year,region,tec) %>%
    summarise(sum = sum(num),.groups = "drop") %>% as.data.frame()
  mat <- get.matrix(region_tec_sum)

  ## 区域技术复杂性
  region <- rownames(mat)
  kci <- KCI(mat, RCA = T)
  morc <- MORc(mat, RCA = T, steps = 20)
  data.frame(kci = kci, morc = morc,year = i) %>%
    rownames_to_column(var = "region")
  # regioncomplexity$year <- i
}

kci_year2 <- function(app_volume,i,j){
  app_volume_year <- filter(app_volume,year %in% c(i,j) )
  region_tec_sum <- group_by(app_volume_year,region,tec) %>%
    summarise(sum = sum(num),.groups = "drop") %>% as.data.frame()
  mat <- get.matrix(region_tec_sum)

  ## 区域技术复杂性
  region <- rownames(mat)
  kci <- KCI(mat, RCA = T)
  morc <- MORc(mat, RCA = T, steps = 20)
  data.frame(kci = kci, morc = morc,year = paste(i,j,sep = "-")) %>%
    rownames_to_column(var = "region")
  # regioncomplexity$year <- i
}


#----香农熵指数-单年----

entropy_year <- function(app_volume,i){
  app_volume_year <- filter(app_volume,year == i )
  region_tec_sum <- group_by(app_volume_year,region,tec) %>%
    summarise(sum = sum(num)) %>% as.data.frame()
  mat <- get.matrix(region_tec_sum)

  ## 区域技术复杂性
  region <- rownames(mat)
  entropy <- entropy(mat)
  data.frame(entropy = entropy,year = i) %>%
    rownames_to_column(var = "region")
  # regioncomplexity$year <- i
}

## 香农熵指数-跨年

entropy2_year <- function(app_volume,i,j){
  app_volume_year <- filter(app_volume,year %in% c(i,j) )
  region_tec_sum <- group_by(app_volume_year,region,tec) %>%
    summarise(sum = sum(num),.groups = "drop") %>% as.data.frame()
  mat <- get.matrix(region_tec_sum)

  ## 区域技术复杂性
  region <- rownames(mat)
  entropy <- entropy(mat)
  data.frame(entropy = entropy,year = paste(i,j,sep = "-")) %>%
    rownames_to_column(var = "region")
  # # regioncomplexity$year <- i
}



#----反射法计算分年产品复杂度列表----

tci_year <- function(app_volume,i){
  app_volume_year <- filter(app_volume,year == i )
  region_tec_sum <- group_by(app_volume_year,region,tec) %>%
    summarise(sum = sum(num),.groups = "drop") %>% as.data.frame()
  mat <- get.matrix(region_tec_sum)

  ## 区域技术复杂性
  region <- rownames(mat)
  tci <- TCI(mat, RCA = T)
  mort <- MORt(mat, RCA = T, steps = 19)
  data.frame(tci = tci, mort = mort,year = i) %>%
    rownames_to_column(var = "tec")
  # regioncomplexity$year <- i
}

tci_year2 <- function(app_volume,i,j){
  app_volume_year <- filter(app_volume,year %in% c(i,j) )
  region_tec_sum <- group_by(app_volume_year,region,tec) %>%
    summarise(sum = sum(num),.groups = "drop") %>% as.data.frame()
  mat <- get.matrix(region_tec_sum)

  ## 区域技术复杂性
  region <- rownames(mat)
  tci <- TCI(mat, RCA = T)
  mort <- MORt(mat, RCA = T, steps = 19)
  data.frame(tci = tci, mort = mort,year = paste(i,j,sep = "-")) %>%
    rownames_to_column(var = "tec")
  # regioncomplexity$year <- i
}


#----Fc法计算分年区域复杂度----

fcc_year <- function(app_volume,i){
  rca_year(app_volume,i) %>%
    as("dgCMatrix") %>%
    complexity_measures(.,method = "fitness") %>%
    # .$complexity_index_product %>%
    .$complexity_index_country %>%
    data.frame(fcc =log(.),year = i) %>%
    rownames_to_column(var = "region")
}

##Fc法计算分年区间复杂度


fcc_year2 <- function(app_volume,i,j){
  rca_year2(app_volume,i,j) %>%
    as("dgCMatrix") %>%
    complexity_measures(.,method = "fitness") %>%
    # .$complexity_index_product %>%
    .$complexity_index_country %>%
    data.frame(fcc =log(.),year = paste(i,j,sep = "-")) %>%
    rownames_to_column(var = "region")
}


#----Fc法计算技术复杂度----

fcp_year <- function(app_volume,i){
  rca_year(app_volume,i) %>%
    as("dgCMatrix") %>%
    complexity_measures(.,method = "fitness") %>%
    # .$complexity_index_product %>%
    .$complexity_index_product %>%
    data.frame(fcp = log(.),year = i) %>%
    rownames_to_column(var = "tec")
}

fcp_year2 <- function(app_volume,i,j){
  rca_year2(app_volume_year,i,j) %>%
    as("dgCMatrix") %>%
    complexity_measures(.,method = "fitness") %>%
    # .$complexity_index_product %>%
    .$complexity_index_product %>%
    data.frame(fcp = log(.),year = paste(i,j,sep = "-")) %>%
    rownames_to_column(var = "tec")
}



#----分年区域-技术rca矩阵----

# 根据输入年度计算rca并对矩阵进行二值化

rca_year <- function(app_volume,i){
  app_volume_year <- filter(app_volume,year == i )
  region_tec_sum <- group_by(app_volume_year,region,tec) %>%
    dplyr::summarise(sum = sum(num),.groups = "drop") %>% as.data.frame()
  mat <-  get.matrix(region_tec_sum)
  RCA(mat,binary = T)
}



rca_year2 <- function(app_volume,i,j){
  app_volume_year <- filter(app_volume,year %in% c(i,j) )
  region_tec_sum <- group_by(app_volume_year,region,tec) %>%
    dplyr::summarise(sum = sum(num),.groups = "drop") %>% as.data.frame()
  mat <-  get.matrix(region_tec_sum)
  RCA(mat,binary = T)
}


# 不做二值化


n_rca_year <- function(app_volume,i){
  app_volume_year <- filter(app_volume,year == i )
  region_tec_sum <- group_by(app_volume_year,region,tec) %>%
    dplyr::summarise(sum = sum(num),.groups = "drop") %>% as.data.frame()
  mat <-  get.matrix(region_tec_sum)
  RCA(mat,binary = F)
}



#----区域复杂性面板数据----

cpanel <- function(app_volume,i,j){
  ci <- c()
  x <- c(i:j)
  for (i in x) {
    a <- kci_year(app_volume,i)
    b <- fcc_year(app_volume,i)
    c <- full_join(b,a,by = c("region","year"))
    ci <- rbind(ci,c)
  }
  return(ci)
}




#----产品复杂性面板数据----

ppanel <- function(app_volume,i,j){
  ci <- c()
  x <- c(i:j)
  for (i in x) {
    a <- tci_year(app_volume,i)
    b <- fcp_year(app_volume,i)
    c <- full_join(b,a,by = c("tec","year"))
    ci <- rbind(ci,c)
  }
  return(ci)
}



#----技术关联度-基于区域技术共现法计算----

#----二模网络技术关联性----

rel_year <- function(app_volume,i,m){
  rca_year(app_volume,i) %>%
    t() %>%
    EconGeo::co.occurrence() %>%
    EconGeo::relatedness(method = m)
}

#二模网络区域关联性

rel2_year <- function(app_volume,i){
  rca_year(app_volume,i) %>%
    EconGeo::co.occurrence() %>%
    EconGeo::relatedness(method = m)
}

#----基于数量共现的区域接近性----


rel_r_year <- function(app_volume,i,m) {
  app_volume |>
    filter(year==i) |>
    select(region,tec,num) |>
    as.data.frame() |>
    EconGeo::get.matrix() |>
    EconGeo::co.occurrence() |>
    EconGeo::relatedness(method = m) |>
    melt() |>
    mutate(year=i)
}



rel_r_panel <- function(app_volume,i,j,m){
  ci <- c()
  x <- c(i:j)
  for (i in x) {
    relden <- rel_r_year(app_volume,i,m)
    ci <- rbind(ci,relden)
  }
  return(ci)
}


#----基于数量共现的技术接近性----


rel_t_year <- function(app_volume,i,m) {
  app_volume |>
    filter(year==i) |>
    select(region,tec,num) |>
    as.data.frame() |>
    EconGeo::get.matrix() |>
    t() |>
    EconGeo::co.occurrence() |>
    EconGeo::relatedness(method = m) |>
    melt() |>
    mutate(year=i)
}



rel_t_panel <- function(app_volume,i,j,m){
  ci <- c()
  x <- c(i:j)
  for (i in x) {
    relden <- rel_t_year(app_volume,i,m)
    ci <- rbind(ci,relden)
  }
  return(ci)
}



#----区域技术密度-基于区域技术RCA共现法获得的技术关联度计算----


rd_year <- function(app_volume,i,m){
  mat <- rca_year(app_volume,i) #获得二模网络
  rel <- rel_year(app_volume,i,m) #获得技术关联性
  EconGeo::relatedness.density(mat,rel) %>%
    get.list() %>%
    data.frame(.,year=i) %>%
    rename(c(Region = "region",Industry="tec",Count="density"))
}

rdpanel <-  function(app_volume,i,j,m){
  ci <- c()
  x <- c(i:j)
  for (i in x) {
    relden <- rd_year(app_volume,i,m)
    ci <- rbind(ci,relden)
  }
  return(ci)
}

#----区域技术密度-基于区域技术数量共现法获得的技术关联度计算----


rd_n_year <- function(app_volume,i,m){
  mat <- rca_year(app_volume,i) #获得二模网络
  rel <- rel_t_year(app_volume,i,m) #获得技术关联性
  EconGeo::relatedness.density(mat,rel) %>%
    get.list() %>%
    data.frame(.,year=i) %>%
    rename(c(Region = "region",Industry="tec",Count="density"))
}

rd_n_panel <-  function(app_volume,i,j,m){
  ci <- c()
  x <- c(i:j)
  for (i in x) {
    relden <- rd_n_year(app_volume,i,m)
    ci <- rbind(ci,relden)
  }
  return(ci)
}



#----区域平均技术密度----

rdav_year <- function(app_volume,i,m){
  mat <- rca_year(app_volume,i) #获得二模网络
  rel <- rel_year(app_volume,i,m) #获得技术关联性
  EconGeo::relatedness.density.int.avg(mat,rel) %>%
    data.frame(rdav=.,year=i) %>%
    rownames_to_column(var = "region") %>%
    rename(c(Region = "region",Industry="tec",Count="density"))

}


rdavpanel <-  function(app_volume,i,j,m){
  ci <- c()
  x <- c(i:j)
  for (i in x) {
    relden <- rdav_year(app_volume,i,m)
    ci <- rbind(ci,relden)
  }
  return(ci)
}


#----区域多样化指数-单年----

div_year <- function(app_volume,i){
  app_volume_year <- filter(app_volume,year==i )
  region_tec_sum <- group_by(app_volume_year,region,tec) %>%
    dplyr::summarise(sum = sum(num),.groups = "drop") %>% as.data.frame()
  mat <-  get.matrix(region_tec_sum)
  EconGeo::diversity(mat,RCA = T) %>% data.frame(diversity=.,year=i) %>% rownames_to_column(var = "region")
}

#----区域多样化指数-面板----

divpanel <-  function(app_volume,i,j){
  ci <- c()
  x <- c(i:j)
  for (i in x) {
    div <- div_year(app_volume,i)
    ci <- rbind(ci,div)
  }
  return(ci)
}

#----技术普遍性指数-单年----


ubi_year <- function(app_volume,i){
  app_volume_year <- filter(app_volume,year==i )
  region_tec_sum <- group_by(app_volume_year,region,tec) %>%
    dplyr::summarise(sum = sum(num),.groups = "drop") %>% as.data.frame()
  mat <-  get.matrix(region_tec_sum)
  EconGeo::ubiquity(mat,RCA = T) %>% data.frame(ubiquity=.,year=i) %>% rownames_to_column(var = "tec")
}

#----技术普遍性指数-面板----


ubipanel <-  function(app_volume,i,j){
  ci <- c()
  x <- c(i:j)
  for (i in x) {
    ubi <- ubi_year(app_volume,i)
    ci <- rbind(ci,ubi)
  }
  return(ci)
}





#----HHI指数----

r_hhi_year <- function(app_volume,i){
  mat <- rca_year(app_volume,i)
  EconGeo::Herfindahl(mat) %>% data.frame(hhi=.,year=i) %>%
    rownames_to_column(var = "region")#行名做city列
}




t_hhi_year <- function(app_volume,i){
  mat <- rca_year(app_volume,i) %>% t()
  EconGeo::Herfindahl(mat) %>% data.frame(hhi=.,year=i) %>%
    rownames_to_column(var = "tec")#行名做city列
}


t_hhipanel <-  function(app_volume,i,j){
  ci <- c()
  x <- c(i:j)
  for (i in x) {
    relden <- t_hhi_year(app_volume,i)
    ci <- rbind(ci,relden)
  }
  return(ci)
}

r_hhipanel <-  function(app_volume,i,j){
  ci <- c()
  x <- c(i:j)
  for (i in x) {
    relden <- r_hhi_year(app_volume,i)
    ci <- rbind(ci,relden)
  }
  return(ci)
}

#----基尼系数----

t_gini_year <- function(app_volume,i){
  mat <- rca_year(app_volume,i)
  EconGeo::Gini(mat) %>% data.frame(.,year=i) %>% rename(c(Industry = "tec",Gini = "gini"))
}



r_gini_year <- function(app_volume,i){
  mat <- rca_year(app_volume,i) %>% t()
  EconGeo::Gini(mat) %>% data.frame(.,year=i) %>% rename(c(Industry = "region",Gini = "gini"))
}



t_ginipanel <-  function(app_volume,i,j){
  ci <- c()
  x <- c(i:j)
  for (i in x) {
    relden <- t_gini_year(app_volume,i)
    ci <- rbind(ci,relden)
  }
  return(ci)
}



r_ginipanel <-  function(app_volume,i,j){
  ci <- c()
  x <- c(i:j)
  for (i in x) {
    relden <- r_gini_year(app_volume,i)
    ci <- rbind(ci,relden)
  }
  return(ci)
}



#----可视化-绘制RCA矩阵上三角----

## 构建绘图函数
plot_rca <- function(app_volume,i){
  rca_n <- rca_year(app_volume,i)
  ## 对corr按照行求和降序
  corr <- rca_n %>%
    # t() %>% #确定最终绘图是否转置
    as.data.frame() %>%
    arrange(-rowSums(.))
  ## 对corr按照列求和降序
  c <- colSums(corr) %>% as.data.frame()#列求和获得一个df
  c <- rownames_to_column(c,var = "tec")#行名做city列
  colnames(c) <- c("tec","sum")#获得列求和的df=c，用来作为列的排序因子
  c <- c %>% arrange(-sum)#列的排序因子按照列求和降序
  c <- c[1] %>% as_vector()#选择排序因子的第一列转化成向量，作为最终排序因子
  corr <- select(corr,c)#根据排序因子c，对corr的列重新排序
  colnames(corr) <- c#根据排序因子对corr数据进行列重命名
  corr <- corr %>% as.matrix()#为了画图，要转换成矩阵格式
  corrplot(corr,method = 'circle',
           mar=c(0, 0, 1, 0),
           tl.col = 'black',
           order = 'original',
           is.corr=F,
           # col.lim=c(0, 1),
           col = COL2("RdBu",200),cl.length = 10,
           cl.pos = "n",
           insig = 'label_sig', pch.cex = 0.9,
           title = i,
           pch.col = 'green', type = 'full'
  )
}


plot_rca2 <- function(app_volume,i,j){
  rca_n <- rca_year2(app_volume,i,j)
  ## 对corr按照行求和降序
  corr <- rca_n %>%
    # t() %>% #确定最终绘图是否转置
    as.data.frame() %>%
    arrange(-rowSums(.))
  ## 对corr按照列求和降序
  c <- colSums(corr) %>% as.data.frame()#列求和获得一个df
  c <- rownames_to_column(c,var = "tec")#行名做city列
  colnames(c) <- c("tec","sum")#获得列求和的df=c，用来作为列的排序因子
  c <- c %>% arrange(-sum)#列的排序因子按照列求和降序
  c <- c[1] %>% as_vector()#选择排序因子的第一列转化成向量，作为最终排序因子
  corr <- select(corr,c)#根据排序因子c，对corr的列重新排序
  colnames(corr) <- c#根据排序因子对corr数据进行列重命名
  corr <- corr %>% as.matrix()#为了画图，要转换成矩阵格式
  corrplot(corr, method = "square",
           mar=c(0, 0, 2, 0),
           tl.col = 'black',
           order = 'original',
           is.corr=F,
           # col.lim=c(0, 1),
           col = COL2("RdBu",200),cl.length = 10,
           cl.pos = "n",
           insig = 'label_sig', pch.cex = 0.9,
           title = paste(i,j,sep = "-"),
           pch.col = 'green', type = 'full'
           # pch.col = 'green', type = 'lower'
  )
}


plot_rca_mini <- function(df,i){
  rca_n <- rca_year(df,i)#获得RCA矩阵
  ## 对corr按照行求和降序
  # rca_n[rca_n==0] <- NA
  corr <- rca_n %>%
    # t() %>% #确定最终绘图是否转置
    as.data.frame() %>%
    arrange(rowSums(.))#根据区域技术多样性进行排序(行求和)
  ## 对corr按照列求和降序
  c <- colSums(corr) %>% as.data.frame()#列求和获得一个df
  c <- rownames_to_column(c,var = "tec")#行名中的区域做为首列
  colnames(c) <- c("tec","sum")#获得列求和的df=c，用来作为列的排序因子
  c <- c %>% arrange(-sum)#列的排序因子按照列求和降序
  c <- c[1] %>% as_vector()#选择排序因子的第一列转化成向量，作为最终排序因子
  corr <- select(corr,c)#根据排序因子c，对corr的列重新排序
  colnames(corr) <- c#根据排序因子对corr数据进行列重命名
  corr <- corr %>% as.matrix()#为了画图，要转换成矩阵格式

  df <- corr %>% get.list()

  #先对三列数据改名字
  colnames(df) <- c("Var1", "Var2", "value")
  mydata <- df
  ggplot(mydata, aes(x= Var2 , y=Var1)) +
    geom_point(data = subset(mydata,value >= 1),
               aes(size=sqrt(value),fill = value),
               shape=22,
               fill = "blue",
               colour="blue",
               show.legend = FALSE
    ) +
    xlab("Tec")+
    ylab("Region")+
    scale_fill_gradientn(colours="white",na.value=NA)+
    scale_size_area(max_size=0.5, guide=FALSE)+
    theme_minimal()+
    labs(title = i)+
    # theme(axis.text.x = element_text(angle = 45, hjust = 1,size = 5))+#旋转X轴的标签
    # theme(axis.text.y = element_text(angle = 45, hjust = 1,size = 5))#旋转X轴的标签
    theme(axis.text.x = element_blank())+#旋转X轴的标签
    theme(axis.text.y = element_blank())#旋转X轴的标签
}


plot_rca_mini2 <- function(app_volume,i){
  rca <- rca_year(app_volume,i) %>% #获得RCA矩阵
    get.list() %>%
    left_join(citycode,by=c("Region"="name")) %>%
    rename(c(Region = "Var1",Industry="Var2",Count="value"))

  ubi <- ubi_year(app_volume,i)
  div <- div_year(app_volume,i)
  div <- div[order(div$diversity),]
  ubi <- ubi[order(-ubi$ubiquity),]

  rca$Var1 <- factor(rca$Var1,levels=div$region)
  rca$Var2 <- factor(rca$Var2,levels=ubi$tec)


  mydata <- rca %>% drop_na()
  ggplot(mydata, aes(x= Var2 , y=Var1)) +
    geom_point(data = subset(mydata,value >= 1),
               aes(shape = 地区,color=地区),
               # shape=21,
               # fill = "blue",
               # colour="blue",
               size=1,
               show.legend = T
    ) +
    xlab("Tec")+
    ylab("Region")+
    scale_fill_gradientn(colours="white",na.value=NA)+
    # scale_size_area(max_size=0.1, guide=FALSE)+
    theme_minimal()+
    labs(title = i)+
    theme(axis.text.x = element_text(angle = 45, hjust = 1,size = 8))+#旋转X轴的标签
    # theme(axis.text.y = element_text(angle = 45, hjust = 1,size = 5))#旋转X轴的标签
    # theme(axis.text.x = element_blank())+#旋转X轴的标签
    theme(axis.text.y = element_blank())#旋转X轴的标签

}







#----进入清单0.1----


#----分年Fleming-基尼系数关系图----


# app_volume_year_fleming_gini <- function(i){
#   app_volume_year <- filter(app_volume,year == i )
#   region_tec_sum <- group_by(app_volume_year,region,tec) %>%
#     dplyr::summarise(sum(num)) %>% as.data.frame()
#   mat <- get.matrix(region_tec_sum)
#
#
#   a <- modular.complexity.avg(mat, sparse = FALSE, list = FALSE)
#   b <- locational.Gini(t(mat))
#   x <- data.frame(a,b) %>%  select(c(2,4))
#   x0 <- data.frame(a,b) %>%  select(c(1,2,4))
#
#
#   est <- bkde2D(x, apply(x, 2, dpik))
#   contour(est$x1, est$x2, est$fhat,
#           nlevels = 15, col = "darkgreen",
#           vfont = c("sans serif", "plain"),
#           xlab = "a",
#           ylab = "b",
#           main = i
#   )
#   points(x, pch = 20)
# }



#----RCA进入清单0.1阈值----


entry.list2 <- function (mat1, mat2, mat3, mat4, mat5, mat6, mat7, mat8, mat9,
                         mat10, mat11, mat12, mat13, mat14, mat15, mat16, mat17,
                         mat18, mat19, mat20)
{
  a <- list(mat1, if (missing(mat2)) NA else mat2, if (missing(mat3)) NA else mat3,
            if (missing(mat4)) NA else mat4, if (missing(mat5)) NA else mat5,
            if (missing(mat6)) NA else mat6, if (missing(mat7)) NA else mat7,
            if (missing(mat8)) NA else mat8, if (missing(mat9)) NA else mat9,
            if (missing(mat10)) NA else mat10, if (missing(mat11)) NA else mat11,
            if (missing(mat12)) NA else mat12, if (missing(mat13)) NA else mat13,
            if (missing(mat14)) NA else mat14, if (missing(mat15)) NA else mat15,
            if (missing(mat16)) NA else mat16, if (missing(mat17)) NA else mat17,
            if (missing(mat18)) NA else mat18, if (missing(mat19)) NA else mat19,
            if (missing(mat20)) NA else mat20)
  cols <- sort(unique(unlist(lapply(a, colnames))))
  rows <- sort(unique(unlist(lapply(a, rownames))))
  unimat <- array(0, dim = c(length(rows), length(cols)),
                  dimnames = list(rows, cols))
  unimat
  {
    n = 2
    nam <- paste("bim", 1, sep = "")
    object = get(paste0("mat", n - 1))
    unimat1 <- unimat
    col <- colnames(unimat1)[colnames(unimat1) %in% colnames(object)]
    row <- rownames(unimat1)[rownames(unimat1) %in% rownames(object)]
    unimat1[row, col] <- object[row, col]
    object <- unimat1
    assign(nam, object)
    nam2 <- paste("bim", 2, sep = "")
    object = get(paste0("mat", n))
    unimat2 <- unimat
    col <- colnames(unimat2)[colnames(unimat2) %in% colnames(object)]
    row <- rownames(unimat2)[rownames(unimat2) %in% rownames(object)]
    unimat2[row, col] <- object[row, col]
    object <- unimat2
    assign(nam2, object)
    bim1[bim1 > 0.1] <- NA
    entry = bim2 - bim1
    entry = get.list(entry)
    colnames(entry) <- c("region", "industry", "entry")
    entry$period <- n
    if (missing(mat3)) {
      return(entry)
    }
    else {
      n = n + 1
      nam <- paste("bim", 1, sep = "")
      object = get(paste0("mat", n - 1))
      unimat1 <- unimat
      col <- colnames(unimat1)[colnames(unimat1) %in%
                                 colnames(object)]
      row <- rownames(unimat1)[rownames(unimat1) %in%
                                 rownames(object)]
      unimat1[row, col] <- object[row, col]
      object <- unimat1
      assign(nam, object)
      nam2 <- paste("bim", 2, sep = "")
      object = get(paste0("mat", n))
      unimat2 <- unimat
      col <- colnames(unimat2)[colnames(unimat2) %in%
                                 colnames(object)]
      row <- rownames(unimat2)[rownames(unimat2) %in%
                                 rownames(object)]
      unimat2[row, col] <- object[row, col]
      object <- unimat2
      assign(nam2, object)
      bim1[bim1 > 0.1] <- NA
      entry2 = bim2 - bim1
      entry2 = get.list(entry2)
      colnames(entry2) <- c("region", "industry", "entry")
      entry2$period <- n
      entry <- rbind(entry, entry2)
    }
    if (missing(mat4)) {
      return(entry)
    }
    else {
      n = n + 1
      nam <- paste("bim", 1, sep = "")
      object = get(paste0("mat", n - 1))
      unimat1 <- unimat
      col <- colnames(unimat1)[colnames(unimat1) %in%
                                 colnames(object)]
      row <- rownames(unimat1)[rownames(unimat1) %in%
                                 rownames(object)]
      unimat1[row, col] <- object[row, col]
      object <- unimat1
      assign(nam, object)
      nam2 <- paste("bim", 2, sep = "")
      object = get(paste0("mat", n))
      unimat2 <- unimat
      col <- colnames(unimat2)[colnames(unimat2) %in%
                                 colnames(object)]
      row <- rownames(unimat2)[rownames(unimat2) %in%
                                 rownames(object)]
      unimat2[row, col] <- object[row, col]
      object <- unimat2
      assign(nam2, object)
      bim1[bim1 > 0.1] <- NA
      entry2 = bim2 - bim1
      entry2 = get.list(entry2)
      colnames(entry2) <- c("region", "industry", "entry")
      entry2$period <- n
      entry <- rbind(entry, entry2)
    }
    if (missing(mat5)) {
      return(entry)
    }
    else {
      n = n + 1
      nam <- paste("bim", 1, sep = "")
      object = get(paste0("mat", n - 1))
      unimat1 <- unimat
      col <- colnames(unimat1)[colnames(unimat1) %in%
                                 colnames(object)]
      row <- rownames(unimat1)[rownames(unimat1) %in%
                                 rownames(object)]
      unimat1[row, col] <- object[row, col]
      object <- unimat1
      assign(nam, object)
      nam2 <- paste("bim", 2, sep = "")
      object = get(paste0("mat", n))
      unimat2 <- unimat
      col <- colnames(unimat2)[colnames(unimat2) %in%
                                 colnames(object)]
      row <- rownames(unimat2)[rownames(unimat2) %in%
                                 rownames(object)]
      unimat2[row, col] <- object[row, col]
      object <- unimat2
      assign(nam2, object)
      bim1[bim1 > 0.1] <- NA
      entry2 = bim2 - bim1
      entry2 = get.list(entry2)
      colnames(entry2) <- c("region", "industry", "entry")
      entry2$period <- n
      entry <- rbind(entry, entry2)
    }
    if (missing(mat6)) {
      return(entry)
    }
    else {
      n = n + 1
      nam <- paste("bim", 1, sep = "")
      object = get(paste0("mat", n - 1))
      unimat1 <- unimat
      col <- colnames(unimat1)[colnames(unimat1) %in%
                                 colnames(object)]
      row <- rownames(unimat1)[rownames(unimat1) %in%
                                 rownames(object)]
      unimat1[row, col] <- object[row, col]
      object <- unimat1
      assign(nam, object)
      nam2 <- paste("bim", 2, sep = "")
      object = get(paste0("mat", n))
      unimat2 <- unimat
      col <- colnames(unimat2)[colnames(unimat2) %in%
                                 colnames(object)]
      row <- rownames(unimat2)[rownames(unimat2) %in%
                                 rownames(object)]
      unimat2[row, col] <- object[row, col]
      object <- unimat2
      assign(nam2, object)
      bim1[bim1 > 0.1] <- NA
      entry2 = bim2 - bim1
      entry2 = get.list(entry2)
      colnames(entry2) <- c("region", "industry", "entry")
      entry2$period <- n
      entry <- rbind(entry, entry2)
    }
    if (missing(mat7)) {
      return(entry)
    }
    else {
      n = n + 1
      nam <- paste("bim", 1, sep = "")
      object = get(paste0("mat", n - 1))
      unimat1 <- unimat
      col <- colnames(unimat1)[colnames(unimat1) %in%
                                 colnames(object)]
      row <- rownames(unimat1)[rownames(unimat1) %in%
                                 rownames(object)]
      unimat1[row, col] <- object[row, col]
      object <- unimat1
      assign(nam, object)
      nam2 <- paste("bim", 2, sep = "")
      object = get(paste0("mat", n))
      unimat2 <- unimat
      col <- colnames(unimat2)[colnames(unimat2) %in%
                                 colnames(object)]
      row <- rownames(unimat2)[rownames(unimat2) %in%
                                 rownames(object)]
      unimat2[row, col] <- object[row, col]
      object <- unimat2
      assign(nam2, object)
      bim1[bim1 > 0.1] <- NA
      entry2 = bim2 - bim1
      entry2 = get.list(entry2)
      colnames(entry2) <- c("region", "industry", "entry")
      entry2$period <- n
      entry <- rbind(entry, entry2)
    }
    if (missing(mat8)) {
      return(entry)
    }
    else {
      n = n + 1
      nam <- paste("bim", 1, sep = "")
      object = get(paste0("mat", n - 1))
      unimat1 <- unimat
      col <- colnames(unimat1)[colnames(unimat1) %in%
                                 colnames(object)]
      row <- rownames(unimat1)[rownames(unimat1) %in%
                                 rownames(object)]
      unimat1[row, col] <- object[row, col]
      object <- unimat1
      assign(nam, object)
      nam2 <- paste("bim", 2, sep = "")
      object = get(paste0("mat", n))
      unimat2 <- unimat
      col <- colnames(unimat2)[colnames(unimat2) %in%
                                 colnames(object)]
      row <- rownames(unimat2)[rownames(unimat2) %in%
                                 rownames(object)]
      unimat2[row, col] <- object[row, col]
      object <- unimat2
      assign(nam2, object)
      bim1[bim1 > 0.1] <- NA
      entry2 = bim2 - bim1
      entry2 = get.list(entry2)
      colnames(entry2) <- c("region", "industry", "entry")
      entry2$period <- n
      entry <- rbind(entry, entry2)
    }
    if (missing(mat9)) {
      return(entry)
    }
    else {
      n = n + 1
      nam <- paste("bim", 1, sep = "")
      object = get(paste0("mat", n - 1))
      unimat1 <- unimat
      col <- colnames(unimat1)[colnames(unimat1) %in%
                                 colnames(object)]
      row <- rownames(unimat1)[rownames(unimat1) %in%
                                 rownames(object)]
      unimat1[row, col] <- object[row, col]
      object <- unimat1
      assign(nam, object)
      nam2 <- paste("bim", 2, sep = "")
      object = get(paste0("mat", n))
      unimat2 <- unimat
      col <- colnames(unimat2)[colnames(unimat2) %in%
                                 colnames(object)]
      row <- rownames(unimat2)[rownames(unimat2) %in%
                                 rownames(object)]
      unimat2[row, col] <- object[row, col]
      object <- unimat2
      assign(nam2, object)
      bim1[bim1 > 0.1] <- NA
      entry2 = bim2 - bim1
      entry2 = get.list(entry2)
      colnames(entry2) <- c("region", "industry", "entry")
      entry2$period <- n
      entry <- rbind(entry, entry2)
    }
    if (missing(mat10)) {
      return(entry)
    }
    else {
      n = n + 1
      nam <- paste("bim", 1, sep = "")
      object = get(paste0("mat", n - 1))
      unimat1 <- unimat
      col <- colnames(unimat1)[colnames(unimat1) %in%
                                 colnames(object)]
      row <- rownames(unimat1)[rownames(unimat1) %in%
                                 rownames(object)]
      unimat1[row, col] <- object[row, col]
      object <- unimat1
      assign(nam, object)
      nam2 <- paste("bim", 2, sep = "")
      object = get(paste0("mat", n))
      unimat2 <- unimat
      col <- colnames(unimat2)[colnames(unimat2) %in%
                                 colnames(object)]
      row <- rownames(unimat2)[rownames(unimat2) %in%
                                 rownames(object)]
      unimat2[row, col] <- object[row, col]
      object <- unimat2
      assign(nam2, object)
      bim1[bim1 > 0.1] <- NA
      entry2 = bim2 - bim1
      entry2 = get.list(entry2)
      colnames(entry2) <- c("region", "industry", "entry")
      entry2$period <- n
      entry <- rbind(entry, entry2)
    }
    if (missing(mat11)) {
      return(entry)
    }
    else {
      n = n + 1
      nam <- paste("bim", 1, sep = "")
      object = get(paste0("mat", n - 1))
      unimat1 <- unimat
      col <- colnames(unimat1)[colnames(unimat1) %in%
                                 colnames(object)]
      row <- rownames(unimat1)[rownames(unimat1) %in%
                                 rownames(object)]
      unimat1[row, col] <- object[row, col]
      object <- unimat1
      assign(nam, object)
      nam2 <- paste("bim", 2, sep = "")
      object = get(paste0("mat", n))
      unimat2 <- unimat
      col <- colnames(unimat2)[colnames(unimat2) %in%
                                 colnames(object)]
      row <- rownames(unimat2)[rownames(unimat2) %in%
                                 rownames(object)]
      unimat2[row, col] <- object[row, col]
      object <- unimat2
      assign(nam2, object)
      bim1[bim1 > 0.1] <- NA
      entry2 = bim2 - bim1
      entry2 = get.list(entry2)
      colnames(entry2) <- c("region", "industry", "entry")
      entry2$period <- n
      entry <- rbind(entry, entry2)
    }
    if (missing(mat12)) {
      return(entry)
    }
    else {
      n = n + 1
      nam <- paste("bim", 1, sep = "")
      object = get(paste0("mat", n - 1))
      unimat1 <- unimat
      col <- colnames(unimat1)[colnames(unimat1) %in%
                                 colnames(object)]
      row <- rownames(unimat1)[rownames(unimat1) %in%
                                 rownames(object)]
      unimat1[row, col] <- object[row, col]
      object <- unimat1
      assign(nam, object)
      nam2 <- paste("bim", 2, sep = "")
      object = get(paste0("mat", n))
      unimat2 <- unimat
      col <- colnames(unimat2)[colnames(unimat2) %in%
                                 colnames(object)]
      row <- rownames(unimat2)[rownames(unimat2) %in%
                                 rownames(object)]
      unimat2[row, col] <- object[row, col]
      object <- unimat2
      assign(nam2, object)
      bim1[bim1 > 0.1] <- NA
      entry2 = bim2 - bim1
      entry2 = get.list(entry2)
      colnames(entry2) <- c("region", "industry", "entry")
      entry2$period <- n
      entry <- rbind(entry, entry2)
    }
    if (missing(mat13)) {
      return(entry)
    }
    else {
      n = n + 1
      nam <- paste("bim", 1, sep = "")
      object = get(paste0("mat", n - 1))
      unimat1 <- unimat
      col <- colnames(unimat1)[colnames(unimat1) %in%
                                 colnames(object)]
      row <- rownames(unimat1)[rownames(unimat1) %in%
                                 rownames(object)]
      unimat1[row, col] <- object[row, col]
      object <- unimat1
      assign(nam, object)
      nam2 <- paste("bim", 2, sep = "")
      object = get(paste0("mat", n))
      unimat2 <- unimat
      col <- colnames(unimat2)[colnames(unimat2) %in%
                                 colnames(object)]
      row <- rownames(unimat2)[rownames(unimat2) %in%
                                 rownames(object)]
      unimat2[row, col] <- object[row, col]
      object <- unimat2
      assign(nam2, object)
      bim1[bim1 > 0.1] <- NA
      entry2 = bim2 - bim1
      entry2 = get.list(entry2)
      colnames(entry2) <- c("region", "industry", "entry")
      entry2$period <- n
      entry <- rbind(entry, entry2)
    }
    if (missing(mat14)) {
      return(entry)
    }
    else {
      n = n + 1
      nam <- paste("bim", 1, sep = "")
      object = get(paste0("mat", n - 1))
      unimat1 <- unimat
      col <- colnames(unimat1)[colnames(unimat1) %in%
                                 colnames(object)]
      row <- rownames(unimat1)[rownames(unimat1) %in%
                                 rownames(object)]
      unimat1[row, col] <- object[row, col]
      object <- unimat1
      assign(nam, object)
      nam2 <- paste("bim", 2, sep = "")
      object = get(paste0("mat", n))
      unimat2 <- unimat
      col <- colnames(unimat2)[colnames(unimat2) %in%
                                 colnames(object)]
      row <- rownames(unimat2)[rownames(unimat2) %in%
                                 rownames(object)]
      unimat2[row, col] <- object[row, col]
      object <- unimat2
      assign(nam2, object)
      bim1[bim1 > 0.1] <- NA
      entry2 = bim2 - bim1
      entry2 = get.list(entry2)
      colnames(entry2) <- c("region", "industry", "entry")
      entry2$period <- n
      entry <- rbind(entry, entry2)
    }
    if (missing(mat15)) {
      return(entry)
    }
    else {
      n = n + 1
      nam <- paste("bim", 1, sep = "")
      object = get(paste0("mat", n - 1))
      unimat1 <- unimat
      col <- colnames(unimat1)[colnames(unimat1) %in%
                                 colnames(object)]
      row <- rownames(unimat1)[rownames(unimat1) %in%
                                 rownames(object)]
      unimat1[row, col] <- object[row, col]
      object <- unimat1
      assign(nam, object)
      nam2 <- paste("bim", 2, sep = "")
      object = get(paste0("mat", n))
      unimat2 <- unimat
      col <- colnames(unimat2)[colnames(unimat2) %in%
                                 colnames(object)]
      row <- rownames(unimat2)[rownames(unimat2) %in%
                                 rownames(object)]
      unimat2[row, col] <- object[row, col]
      object <- unimat2
      assign(nam2, object)
      bim1[bim1 > 0.1] <- NA
      entry2 = bim2 - bim1
      entry2 = get.list(entry2)
      colnames(entry2) <- c("region", "industry", "entry")
      entry2$period <- n
      entry <- rbind(entry, entry2)
    }
    if (missing(mat16)) {
      return(entry)
    }
    else {
      n = n + 1
      nam <- paste("bim", 1, sep = "")
      object = get(paste0("mat", n - 1))
      unimat1 <- unimat
      col <- colnames(unimat1)[colnames(unimat1) %in%
                                 colnames(object)]
      row <- rownames(unimat1)[rownames(unimat1) %in%
                                 rownames(object)]
      unimat1[row, col] <- object[row, col]
      object <- unimat1
      assign(nam, object)
      nam2 <- paste("bim", 2, sep = "")
      object = get(paste0("mat", n))
      unimat2 <- unimat
      col <- colnames(unimat2)[colnames(unimat2) %in%
                                 colnames(object)]
      row <- rownames(unimat2)[rownames(unimat2) %in%
                                 rownames(object)]
      unimat2[row, col] <- object[row, col]
      object <- unimat2
      assign(nam2, object)
      bim1[bim1 > 0.1] <- NA
      entry2 = bim2 - bim1
      entry2 = get.list(entry2)
      colnames(entry2) <- c("region", "industry", "entry")
      entry2$period <- n
      entry <- rbind(entry, entry2)
    }
    if (missing(mat17)) {
      return(entry)
    }
    else {
      n = n + 1
      nam <- paste("bim", 1, sep = "")
      object = get(paste0("mat", n - 1))
      unimat1 <- unimat
      col <- colnames(unimat1)[colnames(unimat1) %in%
                                 colnames(object)]
      row <- rownames(unimat1)[rownames(unimat1) %in%
                                 rownames(object)]
      unimat1[row, col] <- object[row, col]
      object <- unimat1
      assign(nam, object)
      nam2 <- paste("bim", 2, sep = "")
      object = get(paste0("mat", n))
      unimat2 <- unimat
      col <- colnames(unimat2)[colnames(unimat2) %in%
                                 colnames(object)]
      row <- rownames(unimat2)[rownames(unimat2) %in%
                                 rownames(object)]
      unimat2[row, col] <- object[row, col]
      object <- unimat2
      assign(nam2, object)
      bim1[bim1 > 0.1] <- NA
      entry2 = bim2 - bim1
      entry2 = get.list(entry2)
      colnames(entry2) <- c("region", "industry", "entry")
      entry2$period <- n
      entry <- rbind(entry, entry2)
    }
    if (missing(mat18)) {
      return(entry)
    }
    else {
      n = n + 1
      nam <- paste("bim", 1, sep = "")
      object = get(paste0("mat", n - 1))
      unimat1 <- unimat
      col <- colnames(unimat1)[colnames(unimat1) %in%
                                 colnames(object)]
      row <- rownames(unimat1)[rownames(unimat1) %in%
                                 rownames(object)]
      unimat1[row, col] <- object[row, col]
      object <- unimat1
      assign(nam, object)
      nam2 <- paste("bim", 2, sep = "")
      object = get(paste0("mat", n))
      assign(nam2, object)
      unimat2 <- unimat
      col <- colnames(unimat2)[colnames(unimat2) %in%
                                 colnames(object)]
      row <- rownames(unimat2)[rownames(unimat2) %in%
                                 rownames(object)]
      unimat2[row, col] <- object[row, col]
      object <- unimat2
      bim1[bim1 > 0.1] <- NA
      entry2 = bim2 - bim1
      entry2 = get.list(entry2)
      colnames(entry2) <- c("region", "industry", "entry")
      entry2$period <- n
      entry <- rbind(entry, entry2)
    }
    if (missing(mat19)) {
      return(entry)
    }
    else {
      n = n + 1
      nam <- paste("bim", 1, sep = "")
      object = get(paste0("mat", n - 1))
      unimat1 <- unimat
      col <- colnames(unimat1)[colnames(unimat1) %in%
                                 colnames(object)]
      row <- rownames(unimat1)[rownames(unimat1) %in%
                                 rownames(object)]
      unimat1[row, col] <- object[row, col]
      object <- unimat1
      assign(nam, object)
      nam2 <- paste("bim", 2, sep = "")
      object = get(paste0("mat", n))
      unimat2 <- unimat
      col <- colnames(unimat2)[colnames(unimat2) %in%
                                 colnames(object)]
      row <- rownames(unimat2)[rownames(unimat2) %in%
                                 rownames(object)]
      unimat2[row, col] <- object[row, col]
      object <- unimat2
      assign(nam2, object)
      bim1[bim1 > 0.1] <- NA
      entry2 = bim2 - bim1
      entry2 = get.list(entry2)
      colnames(entry2) <- c("region", "industry", "entry")
      entry2$period <- n
      entry <- rbind(entry, entry2)
    }
    if (missing(mat20)) {
      return(entry)
    }
    else {
      n = n + 1
      nam <- paste("bim", 1, sep = "")
      object = get(paste0("mat", n - 1))
      unimat1 <- unimat
      col <- colnames(unimat1)[colnames(unimat1) %in%
                                 colnames(object)]
      row <- rownames(unimat1)[rownames(unimat1) %in%
                                 rownames(object)]
      unimat1[row, col] <- object[row, col]
      object <- unimat1
      assign(nam, object)
      nam2 <- paste("bim", 2, sep = "")
      object = get(paste0("mat", n))
      unimat2 <- unimat
      col <- colnames(unimat2)[colnames(unimat2) %in%
                                 colnames(object)]
      row <- rownames(unimat2)[rownames(unimat2) %in%
                                 rownames(object)]
      unimat2[row, col] <- object[row, col]
      object <- unimat2
      assign(nam2, object)
      bim1[bim1 > 0.1] <- NA
      entry2 = bim2 - bim1
      entry2 = get.list(entry2)
      colnames(entry2) <- c("region", "industry", "entry")
      entry2$period <- n
      entry <- rbind(entry, entry2)
      return(entry)
    }
  }
}

#----RCA进入清单0.5阈值----

entry.list3 <- function (mat1, mat2, mat3, mat4, mat5, mat6, mat7, mat8, mat9,
                         mat10, mat11, mat12, mat13, mat14, mat15, mat16, mat17,
                         mat18, mat19, mat20)
{
  a <- list(mat1, if (missing(mat2)) NA else mat2, if (missing(mat3)) NA else mat3,
            if (missing(mat4)) NA else mat4, if (missing(mat5)) NA else mat5,
            if (missing(mat6)) NA else mat6, if (missing(mat7)) NA else mat7,
            if (missing(mat8)) NA else mat8, if (missing(mat9)) NA else mat9,
            if (missing(mat10)) NA else mat10, if (missing(mat11)) NA else mat11,
            if (missing(mat12)) NA else mat12, if (missing(mat13)) NA else mat13,
            if (missing(mat14)) NA else mat14, if (missing(mat15)) NA else mat15,
            if (missing(mat16)) NA else mat16, if (missing(mat17)) NA else mat17,
            if (missing(mat18)) NA else mat18, if (missing(mat19)) NA else mat19,
            if (missing(mat20)) NA else mat20)
  cols <- sort(unique(unlist(lapply(a, colnames))))
  rows <- sort(unique(unlist(lapply(a, rownames))))
  unimat <- array(0, dim = c(length(rows), length(cols)),
                  dimnames = list(rows, cols))
  unimat
  {
    n = 2
    nam <- paste("bim", 1, sep = "")
    object = get(paste0("mat", n - 1))
    unimat1 <- unimat
    col <- colnames(unimat1)[colnames(unimat1) %in% colnames(object)]
    row <- rownames(unimat1)[rownames(unimat1) %in% rownames(object)]
    unimat1[row, col] <- object[row, col]
    object <- unimat1
    assign(nam, object)
    nam2 <- paste("bim", 2, sep = "")
    object = get(paste0("mat", n))
    unimat2 <- unimat
    col <- colnames(unimat2)[colnames(unimat2) %in% colnames(object)]
    row <- rownames(unimat2)[rownames(unimat2) %in% rownames(object)]
    unimat2[row, col] <- object[row, col]
    object <- unimat2
    assign(nam2, object)
    bim1[bim1 > 0.5] <- NA
    entry = bim2 - bim1
    entry = get.list(entry)
    colnames(entry) <- c("region", "industry", "entry")
    entry$period <- n
    if (missing(mat3)) {
      return(entry)
    }
    else {
      n = n + 1
      nam <- paste("bim", 1, sep = "")
      object = get(paste0("mat", n - 1))
      unimat1 <- unimat
      col <- colnames(unimat1)[colnames(unimat1) %in%
                                 colnames(object)]
      row <- rownames(unimat1)[rownames(unimat1) %in%
                                 rownames(object)]
      unimat1[row, col] <- object[row, col]
      object <- unimat1
      assign(nam, object)
      nam2 <- paste("bim", 2, sep = "")
      object = get(paste0("mat", n))
      unimat2 <- unimat
      col <- colnames(unimat2)[colnames(unimat2) %in%
                                 colnames(object)]
      row <- rownames(unimat2)[rownames(unimat2) %in%
                                 rownames(object)]
      unimat2[row, col] <- object[row, col]
      object <- unimat2
      assign(nam2, object)
      bim1[bim1 > 0.5] <- NA
      entry2 = bim2 - bim1
      entry2 = get.list(entry2)
      colnames(entry2) <- c("region", "industry", "entry")
      entry2$period <- n
      entry <- rbind(entry, entry2)
    }
    if (missing(mat4)) {
      return(entry)
    }
    else {
      n = n + 1
      nam <- paste("bim", 1, sep = "")
      object = get(paste0("mat", n - 1))
      unimat1 <- unimat
      col <- colnames(unimat1)[colnames(unimat1) %in%
                                 colnames(object)]
      row <- rownames(unimat1)[rownames(unimat1) %in%
                                 rownames(object)]
      unimat1[row, col] <- object[row, col]
      object <- unimat1
      assign(nam, object)
      nam2 <- paste("bim", 2, sep = "")
      object = get(paste0("mat", n))
      unimat2 <- unimat
      col <- colnames(unimat2)[colnames(unimat2) %in%
                                 colnames(object)]
      row <- rownames(unimat2)[rownames(unimat2) %in%
                                 rownames(object)]
      unimat2[row, col] <- object[row, col]
      object <- unimat2
      assign(nam2, object)
      bim1[bim1 > 0.5] <- NA
      entry2 = bim2 - bim1
      entry2 = get.list(entry2)
      colnames(entry2) <- c("region", "industry", "entry")
      entry2$period <- n
      entry <- rbind(entry, entry2)
    }
    if (missing(mat5)) {
      return(entry)
    }
    else {
      n = n + 1
      nam <- paste("bim", 1, sep = "")
      object = get(paste0("mat", n - 1))
      unimat1 <- unimat
      col <- colnames(unimat1)[colnames(unimat1) %in%
                                 colnames(object)]
      row <- rownames(unimat1)[rownames(unimat1) %in%
                                 rownames(object)]
      unimat1[row, col] <- object[row, col]
      object <- unimat1
      assign(nam, object)
      nam2 <- paste("bim", 2, sep = "")
      object = get(paste0("mat", n))
      unimat2 <- unimat
      col <- colnames(unimat2)[colnames(unimat2) %in%
                                 colnames(object)]
      row <- rownames(unimat2)[rownames(unimat2) %in%
                                 rownames(object)]
      unimat2[row, col] <- object[row, col]
      object <- unimat2
      assign(nam2, object)
      bim1[bim1 > 0.5] <- NA
      entry2 = bim2 - bim1
      entry2 = get.list(entry2)
      colnames(entry2) <- c("region", "industry", "entry")
      entry2$period <- n
      entry <- rbind(entry, entry2)
    }
    if (missing(mat6)) {
      return(entry)
    }
    else {
      n = n + 1
      nam <- paste("bim", 1, sep = "")
      object = get(paste0("mat", n - 1))
      unimat1 <- unimat
      col <- colnames(unimat1)[colnames(unimat1) %in%
                                 colnames(object)]
      row <- rownames(unimat1)[rownames(unimat1) %in%
                                 rownames(object)]
      unimat1[row, col] <- object[row, col]
      object <- unimat1
      assign(nam, object)
      nam2 <- paste("bim", 2, sep = "")
      object = get(paste0("mat", n))
      unimat2 <- unimat
      col <- colnames(unimat2)[colnames(unimat2) %in%
                                 colnames(object)]
      row <- rownames(unimat2)[rownames(unimat2) %in%
                                 rownames(object)]
      unimat2[row, col] <- object[row, col]
      object <- unimat2
      assign(nam2, object)
      bim1[bim1 > 0.5] <- NA
      entry2 = bim2 - bim1
      entry2 = get.list(entry2)
      colnames(entry2) <- c("region", "industry", "entry")
      entry2$period <- n
      entry <- rbind(entry, entry2)
    }
    if (missing(mat7)) {
      return(entry)
    }
    else {
      n = n + 1
      nam <- paste("bim", 1, sep = "")
      object = get(paste0("mat", n - 1))
      unimat1 <- unimat
      col <- colnames(unimat1)[colnames(unimat1) %in%
                                 colnames(object)]
      row <- rownames(unimat1)[rownames(unimat1) %in%
                                 rownames(object)]
      unimat1[row, col] <- object[row, col]
      object <- unimat1
      assign(nam, object)
      nam2 <- paste("bim", 2, sep = "")
      object = get(paste0("mat", n))
      unimat2 <- unimat
      col <- colnames(unimat2)[colnames(unimat2) %in%
                                 colnames(object)]
      row <- rownames(unimat2)[rownames(unimat2) %in%
                                 rownames(object)]
      unimat2[row, col] <- object[row, col]
      object <- unimat2
      assign(nam2, object)
      bim1[bim1 > 0.5] <- NA
      entry2 = bim2 - bim1
      entry2 = get.list(entry2)
      colnames(entry2) <- c("region", "industry", "entry")
      entry2$period <- n
      entry <- rbind(entry, entry2)
    }
    if (missing(mat8)) {
      return(entry)
    }
    else {
      n = n + 1
      nam <- paste("bim", 1, sep = "")
      object = get(paste0("mat", n - 1))
      unimat1 <- unimat
      col <- colnames(unimat1)[colnames(unimat1) %in%
                                 colnames(object)]
      row <- rownames(unimat1)[rownames(unimat1) %in%
                                 rownames(object)]
      unimat1[row, col] <- object[row, col]
      object <- unimat1
      assign(nam, object)
      nam2 <- paste("bim", 2, sep = "")
      object = get(paste0("mat", n))
      unimat2 <- unimat
      col <- colnames(unimat2)[colnames(unimat2) %in%
                                 colnames(object)]
      row <- rownames(unimat2)[rownames(unimat2) %in%
                                 rownames(object)]
      unimat2[row, col] <- object[row, col]
      object <- unimat2
      assign(nam2, object)
      bim1[bim1 > 0.5] <- NA
      entry2 = bim2 - bim1
      entry2 = get.list(entry2)
      colnames(entry2) <- c("region", "industry", "entry")
      entry2$period <- n
      entry <- rbind(entry, entry2)
    }
    if (missing(mat9)) {
      return(entry)
    }
    else {
      n = n + 1
      nam <- paste("bim", 1, sep = "")
      object = get(paste0("mat", n - 1))
      unimat1 <- unimat
      col <- colnames(unimat1)[colnames(unimat1) %in%
                                 colnames(object)]
      row <- rownames(unimat1)[rownames(unimat1) %in%
                                 rownames(object)]
      unimat1[row, col] <- object[row, col]
      object <- unimat1
      assign(nam, object)
      nam2 <- paste("bim", 2, sep = "")
      object = get(paste0("mat", n))
      unimat2 <- unimat
      col <- colnames(unimat2)[colnames(unimat2) %in%
                                 colnames(object)]
      row <- rownames(unimat2)[rownames(unimat2) %in%
                                 rownames(object)]
      unimat2[row, col] <- object[row, col]
      object <- unimat2
      assign(nam2, object)
      bim1[bim1 > 0.5] <- NA
      entry2 = bim2 - bim1
      entry2 = get.list(entry2)
      colnames(entry2) <- c("region", "industry", "entry")
      entry2$period <- n
      entry <- rbind(entry, entry2)
    }
    if (missing(mat10)) {
      return(entry)
    }
    else {
      n = n + 1
      nam <- paste("bim", 1, sep = "")
      object = get(paste0("mat", n - 1))
      unimat1 <- unimat
      col <- colnames(unimat1)[colnames(unimat1) %in%
                                 colnames(object)]
      row <- rownames(unimat1)[rownames(unimat1) %in%
                                 rownames(object)]
      unimat1[row, col] <- object[row, col]
      object <- unimat1
      assign(nam, object)
      nam2 <- paste("bim", 2, sep = "")
      object = get(paste0("mat", n))
      unimat2 <- unimat
      col <- colnames(unimat2)[colnames(unimat2) %in%
                                 colnames(object)]
      row <- rownames(unimat2)[rownames(unimat2) %in%
                                 rownames(object)]
      unimat2[row, col] <- object[row, col]
      object <- unimat2
      assign(nam2, object)
      bim1[bim1 > 0.5] <- NA
      entry2 = bim2 - bim1
      entry2 = get.list(entry2)
      colnames(entry2) <- c("region", "industry", "entry")
      entry2$period <- n
      entry <- rbind(entry, entry2)
    }
    if (missing(mat11)) {
      return(entry)
    }
    else {
      n = n + 1
      nam <- paste("bim", 1, sep = "")
      object = get(paste0("mat", n - 1))
      unimat1 <- unimat
      col <- colnames(unimat1)[colnames(unimat1) %in%
                                 colnames(object)]
      row <- rownames(unimat1)[rownames(unimat1) %in%
                                 rownames(object)]
      unimat1[row, col] <- object[row, col]
      object <- unimat1
      assign(nam, object)
      nam2 <- paste("bim", 2, sep = "")
      object = get(paste0("mat", n))
      unimat2 <- unimat
      col <- colnames(unimat2)[colnames(unimat2) %in%
                                 colnames(object)]
      row <- rownames(unimat2)[rownames(unimat2) %in%
                                 rownames(object)]
      unimat2[row, col] <- object[row, col]
      object <- unimat2
      assign(nam2, object)
      bim1[bim1 > 0.5] <- NA
      entry2 = bim2 - bim1
      entry2 = get.list(entry2)
      colnames(entry2) <- c("region", "industry", "entry")
      entry2$period <- n
      entry <- rbind(entry, entry2)
    }
    if (missing(mat12)) {
      return(entry)
    }
    else {
      n = n + 1
      nam <- paste("bim", 1, sep = "")
      object = get(paste0("mat", n - 1))
      unimat1 <- unimat
      col <- colnames(unimat1)[colnames(unimat1) %in%
                                 colnames(object)]
      row <- rownames(unimat1)[rownames(unimat1) %in%
                                 rownames(object)]
      unimat1[row, col] <- object[row, col]
      object <- unimat1
      assign(nam, object)
      nam2 <- paste("bim", 2, sep = "")
      object = get(paste0("mat", n))
      unimat2 <- unimat
      col <- colnames(unimat2)[colnames(unimat2) %in%
                                 colnames(object)]
      row <- rownames(unimat2)[rownames(unimat2) %in%
                                 rownames(object)]
      unimat2[row, col] <- object[row, col]
      object <- unimat2
      assign(nam2, object)
      bim1[bim1 > 0.5] <- NA
      entry2 = bim2 - bim1
      entry2 = get.list(entry2)
      colnames(entry2) <- c("region", "industry", "entry")
      entry2$period <- n
      entry <- rbind(entry, entry2)
    }
    if (missing(mat13)) {
      return(entry)
    }
    else {
      n = n + 1
      nam <- paste("bim", 1, sep = "")
      object = get(paste0("mat", n - 1))
      unimat1 <- unimat
      col <- colnames(unimat1)[colnames(unimat1) %in%
                                 colnames(object)]
      row <- rownames(unimat1)[rownames(unimat1) %in%
                                 rownames(object)]
      unimat1[row, col] <- object[row, col]
      object <- unimat1
      assign(nam, object)
      nam2 <- paste("bim", 2, sep = "")
      object = get(paste0("mat", n))
      unimat2 <- unimat
      col <- colnames(unimat2)[colnames(unimat2) %in%
                                 colnames(object)]
      row <- rownames(unimat2)[rownames(unimat2) %in%
                                 rownames(object)]
      unimat2[row, col] <- object[row, col]
      object <- unimat2
      assign(nam2, object)
      bim1[bim1 > 0.5] <- NA
      entry2 = bim2 - bim1
      entry2 = get.list(entry2)
      colnames(entry2) <- c("region", "industry", "entry")
      entry2$period <- n
      entry <- rbind(entry, entry2)
    }
    if (missing(mat14)) {
      return(entry)
    }
    else {
      n = n + 1
      nam <- paste("bim", 1, sep = "")
      object = get(paste0("mat", n - 1))
      unimat1 <- unimat
      col <- colnames(unimat1)[colnames(unimat1) %in%
                                 colnames(object)]
      row <- rownames(unimat1)[rownames(unimat1) %in%
                                 rownames(object)]
      unimat1[row, col] <- object[row, col]
      object <- unimat1
      assign(nam, object)
      nam2 <- paste("bim", 2, sep = "")
      object = get(paste0("mat", n))
      unimat2 <- unimat
      col <- colnames(unimat2)[colnames(unimat2) %in%
                                 colnames(object)]
      row <- rownames(unimat2)[rownames(unimat2) %in%
                                 rownames(object)]
      unimat2[row, col] <- object[row, col]
      object <- unimat2
      assign(nam2, object)
      bim1[bim1 > 0.5] <- NA
      entry2 = bim2 - bim1
      entry2 = get.list(entry2)
      colnames(entry2) <- c("region", "industry", "entry")
      entry2$period <- n
      entry <- rbind(entry, entry2)
    }
    if (missing(mat15)) {
      return(entry)
    }
    else {
      n = n + 1
      nam <- paste("bim", 1, sep = "")
      object = get(paste0("mat", n - 1))
      unimat1 <- unimat
      col <- colnames(unimat1)[colnames(unimat1) %in%
                                 colnames(object)]
      row <- rownames(unimat1)[rownames(unimat1) %in%
                                 rownames(object)]
      unimat1[row, col] <- object[row, col]
      object <- unimat1
      assign(nam, object)
      nam2 <- paste("bim", 2, sep = "")
      object = get(paste0("mat", n))
      unimat2 <- unimat
      col <- colnames(unimat2)[colnames(unimat2) %in%
                                 colnames(object)]
      row <- rownames(unimat2)[rownames(unimat2) %in%
                                 rownames(object)]
      unimat2[row, col] <- object[row, col]
      object <- unimat2
      assign(nam2, object)
      bim1[bim1 > 0.5] <- NA
      entry2 = bim2 - bim1
      entry2 = get.list(entry2)
      colnames(entry2) <- c("region", "industry", "entry")
      entry2$period <- n
      entry <- rbind(entry, entry2)
    }
    if (missing(mat16)) {
      return(entry)
    }
    else {
      n = n + 1
      nam <- paste("bim", 1, sep = "")
      object = get(paste0("mat", n - 1))
      unimat1 <- unimat
      col <- colnames(unimat1)[colnames(unimat1) %in%
                                 colnames(object)]
      row <- rownames(unimat1)[rownames(unimat1) %in%
                                 rownames(object)]
      unimat1[row, col] <- object[row, col]
      object <- unimat1
      assign(nam, object)
      nam2 <- paste("bim", 2, sep = "")
      object = get(paste0("mat", n))
      unimat2 <- unimat
      col <- colnames(unimat2)[colnames(unimat2) %in%
                                 colnames(object)]
      row <- rownames(unimat2)[rownames(unimat2) %in%
                                 rownames(object)]
      unimat2[row, col] <- object[row, col]
      object <- unimat2
      assign(nam2, object)
      bim1[bim1 > 0.5] <- NA
      entry2 = bim2 - bim1
      entry2 = get.list(entry2)
      colnames(entry2) <- c("region", "industry", "entry")
      entry2$period <- n
      entry <- rbind(entry, entry2)
    }
    if (missing(mat17)) {
      return(entry)
    }
    else {
      n = n + 1
      nam <- paste("bim", 1, sep = "")
      object = get(paste0("mat", n - 1))
      unimat1 <- unimat
      col <- colnames(unimat1)[colnames(unimat1) %in%
                                 colnames(object)]
      row <- rownames(unimat1)[rownames(unimat1) %in%
                                 rownames(object)]
      unimat1[row, col] <- object[row, col]
      object <- unimat1
      assign(nam, object)
      nam2 <- paste("bim", 2, sep = "")
      object = get(paste0("mat", n))
      unimat2 <- unimat
      col <- colnames(unimat2)[colnames(unimat2) %in%
                                 colnames(object)]
      row <- rownames(unimat2)[rownames(unimat2) %in%
                                 rownames(object)]
      unimat2[row, col] <- object[row, col]
      object <- unimat2
      assign(nam2, object)
      bim1[bim1 > 0.5] <- NA
      entry2 = bim2 - bim1
      entry2 = get.list(entry2)
      colnames(entry2) <- c("region", "industry", "entry")
      entry2$period <- n
      entry <- rbind(entry, entry2)
    }
    if (missing(mat18)) {
      return(entry)
    }
    else {
      n = n + 1
      nam <- paste("bim", 1, sep = "")
      object = get(paste0("mat", n - 1))
      unimat1 <- unimat
      col <- colnames(unimat1)[colnames(unimat1) %in%
                                 colnames(object)]
      row <- rownames(unimat1)[rownames(unimat1) %in%
                                 rownames(object)]
      unimat1[row, col] <- object[row, col]
      object <- unimat1
      assign(nam, object)
      nam2 <- paste("bim", 2, sep = "")
      object = get(paste0("mat", n))
      assign(nam2, object)
      unimat2 <- unimat
      col <- colnames(unimat2)[colnames(unimat2) %in%
                                 colnames(object)]
      row <- rownames(unimat2)[rownames(unimat2) %in%
                                 rownames(object)]
      unimat2[row, col] <- object[row, col]
      object <- unimat2
      bim1[bim1 > 0.5] <- NA
      entry2 = bim2 - bim1
      entry2 = get.list(entry2)
      colnames(entry2) <- c("region", "industry", "entry")
      entry2$period <- n
      entry <- rbind(entry, entry2)
    }
    if (missing(mat19)) {
      return(entry)
    }
    else {
      n = n + 1
      nam <- paste("bim", 1, sep = "")
      object = get(paste0("mat", n - 1))
      unimat1 <- unimat
      col <- colnames(unimat1)[colnames(unimat1) %in%
                                 colnames(object)]
      row <- rownames(unimat1)[rownames(unimat1) %in%
                                 rownames(object)]
      unimat1[row, col] <- object[row, col]
      object <- unimat1
      assign(nam, object)
      nam2 <- paste("bim", 2, sep = "")
      object = get(paste0("mat", n))
      unimat2 <- unimat
      col <- colnames(unimat2)[colnames(unimat2) %in%
                                 colnames(object)]
      row <- rownames(unimat2)[rownames(unimat2) %in%
                                 rownames(object)]
      unimat2[row, col] <- object[row, col]
      object <- unimat2
      assign(nam2, object)
      bim1[bim1 > 0.5] <- NA
      entry2 = bim2 - bim1
      entry2 = get.list(entry2)
      colnames(entry2) <- c("region", "industry", "entry")
      entry2$period <- n
      entry <- rbind(entry, entry2)
    }
    if (missing(mat20)) {
      return(entry)
    }
    else {
      n = n + 1
      nam <- paste("bim", 1, sep = "")
      object = get(paste0("mat", n - 1))
      unimat1 <- unimat
      col <- colnames(unimat1)[colnames(unimat1) %in%
                                 colnames(object)]
      row <- rownames(unimat1)[rownames(unimat1) %in%
                                 rownames(object)]
      unimat1[row, col] <- object[row, col]
      object <- unimat1
      assign(nam, object)
      nam2 <- paste("bim", 2, sep = "")
      object = get(paste0("mat", n))
      unimat2 <- unimat
      col <- colnames(unimat2)[colnames(unimat2) %in%
                                 colnames(object)]
      row <- rownames(unimat2)[rownames(unimat2) %in%
                                 rownames(object)]
      unimat2[row, col] <- object[row, col]
      object <- unimat2
      assign(nam2, object)
      bim1[bim1 > 0.5] <- NA
      entry2 = bim2 - bim1
      entry2 = get.list(entry2)
      colnames(entry2) <- c("region", "industry", "entry")
      entry2$period <- n
      entry <- rbind(entry, entry2)
      return(entry)
    }
  }
}


