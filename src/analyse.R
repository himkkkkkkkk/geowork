# ============================================================
# New Year Speech Analysis  (2014-2026)
# Outputs:  output/  directory
# ============================================================

library(jsonlite)
library(ggplot2)
library(dplyr)
library(tidyr)
library(forcats)
library(scales)
library(patchwork)
library(wordcloud)
library(RColorBrewer)
library(showtext)
library(sysfonts)
library(stringr)

# ---------- font setup (Chinese) ----------------------------
font_add("SourceHanSans",
         regular = "/usr/share/fonts/adobe-source-han-sans/SourceHanSansCN-Regular.otf",
         bold    = "/usr/share/fonts/adobe-source-han-sans/SourceHanSansCN-Bold.otf")
showtext_auto()
FONT <- "SourceHanSans"

# ---------- output dir --------------------------------------
out_dir <- file.path(dirname(getwd()), "output")   # geowork/output
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
# run from geowork root, so adjust:
out_dir <- "output"
if (!dir.exists(out_dir)) dir.create(out_dir)

# ---------- load all JSON files -----------------------------
json_dir <- "json"
years    <- 2014:2026

load_year <- function(yr) {
  path <- file.path(json_dir, paste0(yr, ".json"))
  if (!file.exists(path)) return(NULL)
  d <- fromJSON(path, simplifyDataFrame = FALSE)

  # keywords table
  kws <- lapply(d$extracted_keywords, function(kw) {
    data.frame(
      year      = yr,
      keyword   = kw$keyword,
      type      = kw$type,
      frequency = kw$frequency,
      stringsAsFactors = FALSE
    )
  })
  kw_df <- do.call(rbind, kws)

  # keyword × category long table
  kw_cat <- lapply(d$extracted_keywords, function(kw) {
    if (length(kw$categories) == 0) return(NULL)
    data.frame(
      year     = yr,
      keyword  = kw$keyword,
      category = unlist(kw$categories),
      frequency = kw$frequency,
      stringsAsFactors = FALSE
    )
  })
  kw_cat_df <- do.call(rbind, Filter(Negate(is.null), kw_cat))

  # category summary table
  cat_sum <- lapply(names(d$category_summary), function(cat) {
    data.frame(
      year     = yr,
      category = cat,
      count    = d$category_summary[[cat]]$count,
      stringsAsFactors = FALSE
    )
  })
  cat_df <- do.call(rbind, cat_sum)

  list(keywords = kw_df, kw_cat = kw_cat_df, categories = cat_df)
}

all <- lapply(years, load_year)
all <- Filter(Negate(is.null), all)

kw_all  <- do.call(rbind, lapply(all, `[[`, "keywords"))
cat_all <- do.call(rbind, lapply(all, `[[`, "categories"))
kw_cat_all <- do.call(rbind, lapply(all, `[[`, "kw_cat"))

# ============================================================
# Colour palette
# ============================================================
CAT_LEVELS <- c("政治","经济","社会","民生","国际形势","科技","文化","体育","环境","军事")
cat_colours <- c(
  "政治"    = "#E63946",
  "经济"    = "#457B9D",
  "社会"    = "#F4A261",
  "民生"    = "#2A9D8F",
  "国际形势" = "#9B59B6",
  "科技"    = "#1D3557",
  "文化"    = "#E9C46A",
  "体育"    = "#264653",
  "环境"    = "#52B788",
  "军事"    = "#BC6C25"
)

TYPE_LEVELS <- c("名词","事件","动宾短语","形容词","地名")
type_colours <- c(
  "名词"    = "#4E79A7",
  "事件"    = "#F28E2B",
  "动宾短语" = "#E15759",
  "形容词"  = "#76B7B2",
  "地名"    = "#59A14F"
)

# ============================================================
# 1.  Total keywords per year  (line + point)
# ============================================================
total_per_year <- kw_all %>%
  group_by(year) %>%
  summarise(total = n(), .groups = "drop")

p1 <- ggplot(total_per_year, aes(year, total)) +
  geom_line(colour = "#457B9D", linewidth = 1.2) +
  geom_point(colour = "#E63946", size = 3) +
  geom_text(aes(label = total), vjust = -0.8, family = FONT, size = 4) +
  scale_x_continuous(breaks = years) +
  labs(title = "历年新年贺词关键词数量变化", x = "年份", y = "关键词数") +
  theme_minimal(base_family = FONT, base_size = 13) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(file.path(out_dir, "01_total_keywords_trend.png"),
       p1, width = 10, height = 5, dpi = 150)
message("Saved 01")

# ============================================================
# 2.  Category count heatmap  (year × category)
# ============================================================
cat_heat <- cat_all %>%
  mutate(category = factor(category, levels = rev(CAT_LEVELS)))

p2 <- ggplot(cat_heat, aes(x = year, y = category, fill = count)) +
  geom_tile(colour = "white", linewidth = 0.4) +
  geom_text(aes(label = ifelse(count > 0, count, "")),
            family = FONT, size = 3.5, colour = "white") +
  scale_fill_gradientn(colours = c("#EFF3FF","#6BAED6","#2171B5","#08306B"),
                       name = "关键词数") +
  scale_x_continuous(breaks = years) +
  labs(title = "历年各类别关键词分布热力图", x = "年份", y = "类别") +
  theme_minimal(base_family = FONT, base_size = 13) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "right")

ggsave(file.path(out_dir, "02_category_heatmap.png"),
       p2, width = 12, height = 6, dpi = 150)
message("Saved 02")

# ============================================================
# 3.  Stacked area chart – category share over years
# ============================================================
cat_share <- cat_all %>%
  group_by(year) %>%
  mutate(share = count / sum(count)) %>%
  ungroup() %>%
  mutate(category = factor(category, levels = CAT_LEVELS))

p3 <- ggplot(cat_share, aes(year, share, fill = category)) +
  geom_area(colour = "white", linewidth = 0.2) +
  scale_fill_manual(values = cat_colours, name = "类别") +
  scale_x_continuous(breaks = years) +
  scale_y_continuous(labels = percent_format()) +
  labs(title = "历年各类别关键词占比（堆叠面积图）",
       x = "年份", y = "占比") +
  theme_minimal(base_family = FONT, base_size = 13) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "right")

ggsave(file.path(out_dir, "03_category_area.png"),
       p3, width = 12, height = 6, dpi = 150)
message("Saved 03")

# ============================================================
# 4.  Keyword type distribution per year (stacked bar)
# ============================================================
type_year <- kw_all %>%
  count(year, type) %>%
  mutate(type = factor(type, levels = TYPE_LEVELS))

p4 <- ggplot(type_year, aes(year, n, fill = type)) +
  geom_col(position = "stack", colour = "white", linewidth = 0.3) +
  scale_fill_manual(values = type_colours, name = "词性/类型") +
  scale_x_continuous(breaks = years) +
  labs(title = "历年关键词词性/类型分布", x = "年份", y = "数量") +
  theme_minimal(base_family = FONT, base_size = 13) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(file.path(out_dir, "04_type_bar.png"),
       p4, width = 12, height = 5, dpi = 150)
message("Saved 04")

# ============================================================
# 5.  Top-20 keywords (by total frequency across all years)
# ============================================================
top20 <- kw_all %>%
  group_by(keyword) %>%
  summarise(total_freq = sum(frequency), years_appeared = n(), .groups = "drop") %>%
  slice_max(total_freq, n = 20) %>%
  mutate(keyword = fct_reorder(keyword, total_freq))

p5 <- ggplot(top20, aes(total_freq, keyword, fill = total_freq)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = total_freq), hjust = -0.2, family = FONT, size = 3.5) +
  scale_fill_gradient(low = "#A8DADC", high = "#1D3557") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "出现频次最高的 20 个关键词（2014–2026）",
       x = "累计频次", y = NULL) +
  theme_minimal(base_family = FONT, base_size = 13)

ggsave(file.path(out_dir, "05_top20_keywords.png"),
       p5, width = 10, height = 7, dpi = 150)
message("Saved 05")

# ============================================================
# 6.  Category totals – overall bar chart
# ============================================================
cat_total <- cat_all %>%
  group_by(category) %>%
  summarise(total = sum(count), .groups = "drop") %>%
  mutate(category = fct_reorder(category, total))

p6 <- ggplot(cat_total, aes(total, category, fill = category)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = total), hjust = -0.2, family = FONT, size = 4) +
  scale_fill_manual(values = cat_colours) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "各类别关键词总计（2014–2026）",
       x = "关键词数（各年累计）", y = NULL) +
  theme_minimal(base_family = FONT, base_size = 13)

ggsave(file.path(out_dir, "06_category_total.png"),
       p6, width = 9, height = 5, dpi = 150)
message("Saved 06")

# ============================================================
# 7.  Keyword type pie chart (overall)
# ============================================================
type_total <- kw_all %>%
  count(type) %>%
  mutate(pct = n / sum(n),
         label = paste0(type, "\n", n, " (", percent(pct, 1), ")"))

p7 <- ggplot(type_total, aes(x = "", y = n, fill = type)) +
  geom_col(width = 1, colour = "white") +
  coord_polar(theta = "y") +
  geom_text(aes(label = label),
            position = position_stack(vjust = 0.5),
            family = FONT, size = 4) +
  scale_fill_manual(values = type_colours, name = "类型") +
  labs(title = "关键词类型总体分布（2014–2026）") +
  theme_void(base_family = FONT, base_size = 13) +
  theme(legend.position = "none")

ggsave(file.path(out_dir, "07_type_pie.png"),
       p7, width = 7, height = 7, dpi = 150)
message("Saved 07")

# ============================================================
# 8.  Line chart – top-5 categories over years
# ============================================================
top5_cats <- cat_total %>% slice_max(total, n = 5) %>% pull(category) %>% as.character()

cat_line <- cat_all %>%
  filter(category %in% top5_cats) %>%
  mutate(category = factor(category, levels = top5_cats))

p8 <- ggplot(cat_line, aes(year, count, colour = category, group = category)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2.5) +
  scale_colour_manual(values = cat_colours[top5_cats], name = "类别") +
  scale_x_continuous(breaks = years) +
  labs(title = "主要类别关键词数量年度变化（Top 5 类别）",
       x = "年份", y = "关键词数") +
  theme_minimal(base_family = FONT, base_size = 13) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(file.path(out_dir, "08_top5_category_trend.png"),
       p8, width = 11, height = 5, dpi = 150)
message("Saved 08")

# ============================================================
# 9.  Word cloud – ALL years combined
# ============================================================
wc_data <- kw_all %>%
  group_by(keyword) %>%
  summarise(freq = sum(frequency), .groups = "drop") %>%
  arrange(desc(freq))

png(file.path(out_dir, "09_wordcloud_all.png"),
    width = 1400, height = 900, res = 150)
par(family = "SourceHanSans", bg = "#F8F9FA")
wordcloud(
  words  = wc_data$keyword,
  freq   = wc_data$freq,
  min.freq = 1,
  max.words = 80,
  random.order = FALSE,
  rot.per = 0,
  colors = brewer.pal(8, "Dark2"),
  scale  = c(4, 0.6)
)
title("新年贺词关键词词云（2014–2026）", family = "SourceHanSans", cex.main = 1.2)
dev.off()
message("Saved 09")

# ============================================================
# 10. Word cloud per era  (2014-18 / 2019-22 / 2023-26)
# ============================================================
era_wc <- function(yr_from, yr_to, label, filename) {
  d <- kw_all %>%
    filter(year >= yr_from, year <= yr_to) %>%
    group_by(keyword) %>%
    summarise(freq = sum(frequency), .groups = "drop") %>%
    arrange(desc(freq))

  png(file.path(out_dir, filename), width = 1000, height = 700, res = 130)
  par(family = "SourceHanSans", bg = "#F8F9FA")
  wordcloud(
    words  = d$keyword,
    freq   = d$freq,
    min.freq = 1,
    max.words = 60,
    random.order = FALSE,
    rot.per = 0,
    colors = brewer.pal(8, "Set2"),
    scale  = c(3.5, 0.5)
  )
  title(label, family = "SourceHanSans", cex.main = 1.1)
  dev.off()
  message("Saved ", filename)
}

era_wc(2014, 2018, "关键词词云（2014–2018）", "10a_wordcloud_2014_2018.png")
era_wc(2019, 2022, "关键词词云（2019–2022）", "10b_wordcloud_2019_2022.png")
era_wc(2023, 2026, "关键词词云（2023–2026）", "10c_wordcloud_2023_2026.png")

# ============================================================
# 11.  Faceted bar – category distribution per year
# ============================================================
p11 <- cat_all %>%
  mutate(category = factor(category, levels = CAT_LEVELS)) %>%
  ggplot(aes(category, count, fill = category)) +
  geom_col(show.legend = FALSE) +
  scale_fill_manual(values = cat_colours) +
  facet_wrap(~year, ncol = 4) +
  labs(title = "各年度分类别关键词数量", x = NULL, y = "数量") +
  theme_minimal(base_family = FONT, base_size = 10) +
  theme(axis.text.x = element_text(angle = 60, hjust = 1, size = 7),
        strip.text = element_text(face = "bold"))

ggsave(file.path(out_dir, "11_facet_category_per_year.png"),
       p11, width = 14, height = 10, dpi = 150)
message("Saved 11")

# ============================================================
message("\n========================================")
message("All plots saved to:  ", normalizePath(out_dir))
message("========================================")
