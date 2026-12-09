# ============================================================
# 完整绘图脚本（一次性运行）
# ============================================================

library(ggplot2)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)
library(patchwork)
library(readxl)
library(dplyr)

# ---------- 1. 读取数据 ----------
df <- read_excel(
  "D:/2026/AA综述图片汇总/研究点位分布图/45篇文献_经度纬度物种_补充核查版261102.xlsx",
  sheet = "原文核查修订版"
)

df_clean <- df %>%
  filter(`建议用于地图` == "是") %>%
  filter(!is.na(.[[2]]), !is.na(.[[3]])) %>%
  rename(study = 1, lon = 2, lat = 3, species = 4, location = 5) %>%
  mutate(lon = as.numeric(lon), lat = as.numeric(lat)) %>%
  filter(lon >= -180 & lon <= 180, lat >= -90 & lat <= 90)

# ---------- 2. 创建绘图数据 ----------
df_points <- df_clean

df_plot <- df_clean %>%
  mutate(lon_plot = lon)

# ---------- 4. 世界底图 ----------
world <- ne_countries(scale = "medium", returnclass = "sf")

# ---------- 5. 自动计算三个放大区域的点范围 ----------
us_points <- df_points %>% filter(lon >= -90 & lon <= -65, lat >= 25 & lat <= 45)
eu_points <- df_points %>% filter(lon >= -12 & lon <= 25, lat >= 35 & lat <= 62)
ea_points <- df_points %>% filter(lon >= 117 & lon <= 132, lat >= 24 & lat <= 42)

us_xmin <- min(us_points$lon) - 2; us_xmax <- max(us_points$lon) + 2
us_ymin <- min(us_points$lat) - 2; us_ymax <- max(us_points$lat) + 2
eu_xmin <- min(eu_points$lon) - 2; eu_xmax <- max(eu_points$lon) + 2
eu_ymin <- min(eu_points$lat) - 2; eu_ymax <- max(eu_points$lat) + 2
ea_xmin <- min(ea_points$lon) - 2; ea_xmax <- max(ea_points$lon) + 2
ea_ymin <- min(ea_points$lat) - 2; ea_ymax <- max(ea_points$lat) + 2

# ---------- 6. 主世界地图 ----------
p_world <- ggplot() +
  geom_sf(data = world, fill = "#D9D9D9", color = NA) +
  geom_point(data = df_plot, aes(x = lon_plot, y = lat),
             color = "#E6550D", size = 2.5, alpha = 0.85) +
  annotate("rect", xmin = us_xmin, xmax = us_xmax,
           ymin = us_ymin, ymax = us_ymax, fill = NA, color = "black", linewidth = 0.6) +
  annotate("rect", xmin = eu_xmin, xmax = eu_xmax,
           ymin = eu_ymin, ymax = eu_ymax, fill = NA, color = "black", linewidth = 0.6) +
  annotate("rect", xmin = ea_xmin, xmax = ea_xmax,
           ymin = ea_ymin, ymax = ea_ymax, fill = NA, color = "black", linewidth = 0.6) +
  theme_void() +
  theme(panel.background = element_rect(fill = "white", color = NA),
        plot.margin = margin(5, 0, 5, 0)) +   # 主图边距左右0
  coord_sf(xlim = c(-180, 180), ylim = c(-55, 75), expand = TRUE)  # 改为 expand = TRUE

# ---------- 7. 子图A ----------
p_us <- ggplot() +
  geom_sf(data = world, fill = "#D9D9D9", color = NA) +
  geom_point(data = df_points, aes(x = lon, y = lat),
             color = "#E6550D", size = 3, alpha = 0.9) +
  theme_void() +
  theme(panel.background = element_rect(fill = "white", color = NA),
        plot.title = element_text(hjust = 0.5, size = 11, face = "bold"),
        plot.margin = margin(5, 0, 5, 0)) +
  labs(title = "USA (East Coast)") +
  coord_sf(xlim = c(us_xmin, us_xmax), ylim = c(us_ymin, us_ymax), expand = TRUE)  # 改为 TRUE

# ---------- 8. 子图B ----------
p_eu <- ggplot() +
  geom_sf(data = world, fill = "#D9D9D9", color = NA) +
  geom_point(data = df_points, aes(x = lon, y = lat),
             color = "#E6550D", size = 3, alpha = 0.9) +
  theme_void() +
  theme(panel.background = element_rect(fill = "white", color = NA),
        plot.title = element_text(hjust = 0.5, size = 11, face = "bold"),
        plot.margin = margin(5, 0, 5, 0)) +
  labs(title = "Europe") +
  coord_sf(xlim = c(eu_xmin, eu_xmax), ylim = c(eu_ymin, eu_ymax), expand = TRUE)

# ---------- 子图C ----------
p_ea <- ggplot() +
  geom_sf(data = world, fill = "#D9D9D9", color = NA) +
  geom_point(data = df_points, aes(x = lon, y = lat),
             color = "#E6550D", size = 3, alpha = 0.9) +
  theme_void() +
  theme(panel.background = element_rect(fill = "white", color = NA),
        plot.title = element_text(hjust = 0.5, size = 11, face = "bold"),
        plot.margin = margin(5, 0, 5, 0)) +
  labs(title = "East China & Yellow Sea") +
  coord_sf(xlim = c(ea_xmin, ea_xmax), ylim = c(ea_ymin, ea_ymax), expand = TRUE)


# ---------- 9. 拼图 ----------
bottom_row <- (
  plot_spacer() +
    p_us +
    plot_spacer() +
    p_eu +
    plot_spacer() +
    p_ea +
    plot_spacer()
) +
  plot_layout(
    widths = c(
      0.8,   # 左边空白
      1,     # USA
      0.45,  # USA-Europe 间距
      1,     # Europe
      0.45,  # Europe-China 间距
      1,     # China
      0.8    # 右边空白
    )
  )

# ---------- 10. 最终拼图 ----------
final_plot <- p_world / bottom_row +
  plot_layout(
    heights = c(1.7, 1)
  )

# ---------- 11. 导出 ----------
ggsave(
  "D:/2026/AA综述图片汇总/研究点位分布图/点位分布图核查版02.png",
  plot = final_plot,
  width = 16,
  height = 8,
  dpi = 600,
  bg = "white"
)