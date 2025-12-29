library(sf)
library(terra)
library(corrplot)
library(openxlsx)
library(corrgram)
library(tidyverse)
library(PerformanceAnalytics)

# 把所有tif文件和shp文件都放入同一个文件夹中
# 栅格数据命名格式为CS2020.tif或者WY_2020.tif,边界命名无要求
# 设置工作空间，修改为自己的路径("C:/your/path/here")

setwd("F:/sj/pearson")

########################################################
###########只有数据没有对齐才执行这个步骤###############
########################################################

# 读取参考栅格，把所有栅格数据都对齐到这个栅格上
# 修改成自己的文件名（此文件也要在文件夹中）
rast("WC2020.tif") -> ref

# 获取文件列表，如果修改年份(pattern = "2020.tif$"，此处为提取所有2020年的tif文件)
list.files(pattern = "2020.tif$", full.names = TRUE) -> files

# 使用walk进行批量处理
walk(files, function(file) {
  rast(file) -> es
  project(es,ref) |> 
    resample(ref) |> 
    crop(ref) |> 
    mask(ref) |> 
    writeRaster(filename = file, overwrite = TRUE)
}, .progress = TRUE)

########################################################
###########设置随机点，将数据读取到随机点###############
########################################################

# 读取研究区边界shp
read_sf("study.shp") -> yjq

# 在研究区内生成随机点,根据研究区自行修改，随机点个数
random_points <- st_sample(yjq, size = 10000, type = "random")

# 随机点可视化
ggplot() +
  geom_sf(data = yjq, fill = "transparent", color = "black") +
  geom_sf(data = random_points, color = "red", size = 0.01)

# 转换数据格式
random_points <- vect(random_points)

# 函数读取每个栅格文件，并且根据随机点提取值
pro <- function(x){
  rast(x) -> es
  names(es) <- str_sub(basename(x), 1, 2)
  terra::extract(es, random_points) -> ess
}

# 应用函数
map(files, pro) |> 
  flatten() |>
  bind_cols() |>
  # 注意这里需要修改，如果有四项生态系统服务，就是下面这样；如果有三项就是c(2,4,6)
  dplyr::select(c(2,4,6,8,10)) |> 
  # 剔除空值
  drop_na() |> 
  # 标准化
  scale() -> ess

#转为矩阵
dat <- as.matrix(ess)

#相关系数矩阵
corr <- cor(dat, method = "spearman")

#输出系数矩阵
corr |> 
  as_tibble() |> 
  write.xlsx("相关系数矩阵2020.xlsx")

#相关性显著性检验
testRes <- cor.mtest(dat,conf.level = 0.95)
testRes$p

#相关性显著性检验结果输出
testRes$p |> 
  as_tibble() |> 
  openxlsx::write.xlsx("显著性检验2020.xlsx")

# 1️⃣ 主图绘制（带椭圆和相关系数，不显示星号））
corrplot(corr, 
         method = "ellipse", # 替代 "circle"
         type = "lower", 
         diag = FALSE,
         tl.col = 'black', 
         tl.cex = 1.5,
         number.cex = 1.5,
         cl.cex = 1.5,
         p.mat = testRes$p, 
         insig = 'n', 
         sig.level = c(0.001, 0.01, 0.05), 
         pch.cex = 1.5,
         pch.col = 'black',
         addCoef.col = "black")
# 2️⃣ 添加显著性星号，向下偏移（约等于2cm = 0.25图单位）
# 构造星号矩阵
star_matrix <- matrix("", nrow = nrow(corr), ncol = ncol(corr))
star_matrix[testRes$p <= 0.001] <- "***"
star_matrix[testRes$p > 0.001 & testRes$p <= 0.01] <- "**"
star_matrix[testRes$p > 0.01 & testRes$p <= 0.05] <- "*"

# 计算绘图下标位置（i > j 表示下三角）
for (i in 1:nrow(corr)) {
  for (j in 1:ncol(corr)) {
    if (i > j) {
      stars <- star_matrix[i, j]
      if (stars != "") {
        # y坐标向下偏移（原点在左下角，单位近似为图单位，约等于2cm ≈ 0.25）
        text(x = j, y = nrow(corr) - i + 1 - 0.25, 
             labels = stars, 
             cex = 1.5, col = "black")
      }
    }
  }
}
#混合型(⭐️⭐️⭐️⭐️⭐️)
corrplot(corr,method = 'number',type = 'lower',tl.pos = 'lt',tl.col = "black")
corrplot(corr,method = 'pie',type='upper',add = T,tl.pos = 'n',cl.pos = "n",diag = F,p.mat = testRes$p,sig.level=c(0.001,0.01,0.05),pch.cex=1.5,insig = 'label_sig', tl.col = "black")


#圆形(不推荐)
corrplot(corr, tl.col = 'black', p.mat = corr1$p, 
         insig = 'label_sig', sig.level = c(0.001,0.01,0.05), pch.cex = 0.9,
         pch.col = 'black', type = 'lower', method = 'circle', diag = FALSE, addCoef.col = "black")

corrplot(corr, method = "circle", 
         type="lower",diag=FALSE, 
         addCoef.col = "black",
         order='original',
         tl.col="black",tl.cex=1.5,number.cex = 1.5,cl.cex = 1.5)
#圆形(不推荐)
corrplot(corr, tl.col = 'black', p.mat = corr1$p, 
         insig = 'label_sig', sig.level = c(0.001,0.01,0.05), pch.cex = 0.9,
         pch.col = 'black', type = 'lower', method = 'circle', diag = FALSE, addCoef.col = "black")


corrplot(corr, method = "circle", 
         type="lower",diag=FALSE, 
         addCoef.col = "black",
         order='original',
         tl.col="black",tl.cex=1.5,number.cex = 1.5,cl.cex = 1.5)

#方块
corrplot(corr,method = 'square')
#扇形
corrplot(corr,method = 'pie')
#数字
corrplot(corr,method = 'number')

#色块
corrplot(corr,method = 'color')
#阴影只针对负相关
corrplot(corr,method = 'shade')
#下三角
corrplot(corr,method = 'shade',type = "lower", tl.srt = 0)
#上三角
corrplot(corr,method = 'ellipse',type = "upper")
#混合
corrplot.mixed(corr,lower = 'number',upper='pie')
corrplot.mixed(corr,lower = 'color',upper='number')
#叠加显著性标记——不显著的画x
corrplot(corr,p.mat = testRes$p,sig.level = 0.10)

corrplot(corr, tl.col = 'black', order = 'hclust')


corr1 <- cor.mtest(dat)
corr1$p

corr2 <- cor.test(dat[,1],dat[,2])
corr2

corrplot(corr, tl.col = 'black', order = 'hclust', p.mat = corr1$p, insig = 'blank')

corrplot(corr, tl.col = 'black', order = 'hclust', p.mat = corr1$p, 
         insig = 'label_sig', sig.level = c(0.001,0.01,0.05), pch.cex = 0.9,
         pch.col = 'green')

corrplot(corr, tl.col = 'black', order = 'hclust', p.mat = corr1$p, 
         insig = 'label_sig', sig.level = c(0.001,0.01,0.05), pch.cex = 0.9,
         pch.col = 'green', type = 'lower')

corrplot(corr, tl.col = 'black', order = 'hclust', p.mat = corr1$p, 
         insig = 'label_sig', sig.level = c(0.001,0.01,0.05), pch.cex = 0.9,
         pch.col = 'green', type = 'lower', method = 'color')

# 换一种样式 
corrgram(dat[,1:4],cor.method = "spearman")
corrgram(dat[,1:4],order=F,lower.panel = panel.shade,upper.panel = panel.pie,cor.method = "spearman")

# 再换一种样式
my_data <- dat
chart.Correlation(my_data, histogram=TRUE, pch=19)