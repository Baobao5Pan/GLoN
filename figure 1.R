## =========================================================
## 0. 加载包
## =========================================================
library(tidyverse)    # dplyr, ggplot2
library(maps)         # 世界地图
library(MASS)         # kde2d 做 2D KDE
library(scales)       # squish
library(viridisLite)  # viridis 调色

## =========================================================
## 1. 读入数据 + 清洗
## =========================================================

# 修改为你自己的路径
fp <- "C:/Users/baobaop/OneDrive - The University of Melbourne/Desktop/PFL/global_meata-analysis/整理_经纬度_正负数.csv"

# 1.1 读入；假设第一行就是 lat/lon/type/study 等正式表头
raw <- read.csv(fp, check.names = FALSE, stringsAsFactors = FALSE)

# 如果你的列名就是 lat / lon / type / study，下面可以直接用；
# 如果不一样，把下面四个变量改成对应的列名即可：
lat_col   <- "Lat"
lon_col   <- "Long"
type_col  <- "type"
study_col <- "study"

# 1.2 选取并标准化这四个变量
dat <- raw %>%
  transmute(
    lat   = suppressWarnings(as.numeric(.data[[lat_col]])),
    lon   = suppressWarnings(as.numeric(.data[[lon_col]])),
    type  = .data[[type_col]],
    study = .data[[study_col]]
  ) %>%
  # 去掉缺失和非法经纬度
  filter(!is.na(lat), !is.na(lon)) %>%
  filter(between(lat, -90, 90), between(lon, -180, 180)) %>%
  mutate(
    type  = as.factor(type),
    study = as.factor(study)
  )

# 看一下每个 type / study 的点数
summary_tbl <- dat %>%
  count(type, study, name = "n_points") %>%
  arrange(type, desc(n_points))
print(summary_tbl)

## =========================================================
## 2. 全局经纬度范围 & 世界底图
## =========================================================

world <- map_data("world")

lon_range <- range(dat$lon, na.rm = TRUE)
lat_range <- range(dat$lat, na.rm = TRUE)
lon_pad   <- 5   # 左右多留一点边
lat_pad   <- 5   # 上下多留一点边

## =========================================================
## 3. 归一化 KDE：ndensity ∈ [0, 1]
##    注意：这里输入的 df_coords 只包含唯一经纬度（已经去重）
## =========================================================

make_kde_ndensity <- function(df_coords, n_grid = 200) {
  if (nrow(df_coords) < 3) return(NULL)
  
  kde <- with(
    df_coords,
    kde2d(
      x   = lon,
      y   = lat,
      n   = n_grid,
      lims = c(
        lon_range[1] - lon_pad,
        lon_range[2] + lon_pad,
        lat_range[1] - lat_pad,
        lat_range[2] + lat_pad
      ),
      h = c(20, 10)    # 关键：显式指定带宽，单位是“度”
      # 比默认的小 -> 热点更局部、不会连成一条
    )
  )
  
  z <- kde$z
  zmax <- max(z, na.rm = TRUE)
  z_nd <- if (zmax > 0) z / zmax else 0
  
  expand.grid(lon = kde$x, lat = kde$y) |>
    mutate(ndensity = as.vector(z_nd))
}

## =========================================================
## 4. 单个 type 的画图函数
##    - 背景：去重后的经纬度做 KDE，归一化 0–1，0 = 白色
##    - 点：对 (type, lon, lat, study) 去重，用不同颜色空心圆
## =========================================================

plot_ndensity_by_type <- function(df_type, main_title = NULL, n_grid = 200) {
  # 1) KDE 只用唯一经纬度：每个 type 中相同 lat/lon 只算一次
  coords_unique <- df_type %>%
    distinct(lon, lat)        # 这里不带 study，保证相同坐标只算一次
  
  kde_df <- make_kde_ndensity(coords_unique, n_grid = n_grid)
  if (is.null(kde_df)) return(NULL)
  
  # 2) 点图：每个 type 中 (lon, lat, study) 唯一一条，防止重复盖在同一位置
  points_df <- df_type %>%
    distinct(lon, lat, study, .keep_all = FALSE)
  
  ggplot() +
    # 归一化 density 栅格：0=白色，1=viridis 深色
    geom_raster(
      data = kde_df,
      aes(x = lon, y = lat, fill = ndensity),
      interpolate = TRUE,
      alpha = 0.9
    ) +
    # 世界海岸线
    geom_polygon(
      data   = world,
      aes(x = long, y = lat, group = group),
      fill   = NA,
      color  = "grey80",
      linewidth = 0.25
    ) +
    # 不同 study 不同颜色的空心圆
    geom_point(
      data = points_df,
      aes(x = lon, y = lat, color = study),
      shape     = 1,          # 空心圆
      size      = 1.2,        # 更小一点
      stroke    = 0.5,
      alpha     = 0.6,        # 半透明，叠加时还能透出下面的点
      position  = position_jitter(width = 0.5, height = 0.5)  
      # jitter 的单位是“度”，0.5° 在这个尺度上看起来只是很轻微的散开
    ) +
    coord_fixed(
      xlim   = c(lon_range[1] - lon_padata:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAABIAAAASCAYAAABWzo5XAAAAbElEQVR4Xs2RQQrAMAgEfZgf7W9LAguybljJpR3wEse5JOL3ZObDb4x1loDhHbBOFU6i2Ddnw2KNiXcdAXygJlwE8OFVBHDgKrLgSInN4WMe9iXiqIVsTMjH7z/GhNTEibOxQswcYIWYOR/zAjBJfiXh3jZ6AAAAAElFTkSuQmCCd, lon_range[2] + lon_pad),
      ylim   = c(lat_range[1] - lat_pad, lat_range[2] + lat_pad),
      expand = FALSE
    ) +
    scale_fill_gradient(
      low    = "white",
      high   = "#d7301f",   # 深橙红，你也可以换成别的橙色
      limits = c(0, 1),
      oob    = squish,
      name   = "Normalised density\n(0–1)"
    ) +
    labs(
      x = "Longitude",
      y = "Latitude",
      title = main_title %||% paste0(unique(df_type$type), " — normalised spatial density"),
      color = "Study"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      panel.grid      = element_blank(),
      plot.title      = element_text(face = "bold"),
      legend.position = "right",
      # 每个世界地图加黑色边框
      panel.border    = element_rect(colour = "black", fill = NA, linewidth = 0.6)
    )
}

## =========================================================
## 5. 按 type 生成单独图并保存
## =========================================================

plots_nd <- dat %>%
  split(.$type) %>%
  imap(~ plot_ndensity_by_type(.x))

# 先手动看一张，例如：
# print(plots_nd[["N2O"]])

out_dir <- "density_nd_0_1_by_type_colored_study_uniqueCoords"
dir.create(out_dir, showWarnings = FALSE)

walk2(
  plots_nd,
  names(plots_nd),
  ~ if (!is.null(.x)) {
    ggsave(
      filename = file.path(out_dir, paste0(.y, "_ndensity_map.png")),
      plot     = .x,
      width    = 8,
      height   = 5,
      dpi      = 300
    )
  }
)

message("归一化 density 图已保存到: ", out_dir)
