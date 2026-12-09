# 图2：分组森林图、效应量热图、组间对比。
# 在RStudio中打开并运行本文件。只需修改下面的INPUT_FILE即可更换原始工作簿。
# 原表只提供标为SD的列；本图是按独立两组及工作独立抽样误差假设得到的探索性重建。
# 原始记录不聚合、不按效应大小删行；缺失n/均值/SD的记录单独导出。
# 方法：（Viechtbauer.，2010）；（Pustejovsky & Tipton.，2018）。完整文献写入结果说明。

try(Sys.setlocale("LC_CTYPE", "Chinese (Simplified)_China.utf8"), silent = TRUE)
options(stringsAsFactors = FALSE)
INPUT_FILE <- "D:/2026/AA综述数据挖掘/New-Stata extraction-20261027.xlsx"
SHEET <- "Merge"
GROUP_BY <- "bivalve_group"  # 可改为 "setting"；不要把类群和研究场景混为同一个变量。
REFERENCE_GROUP <- if (GROUP_BY == "setting") "Aquaculture" else "Oysters"
# 仅对以下11个指标拟合模型并绘图；顺序与用户指定的三组指标一致。
ENDPOINTS <- c(
  "NH4_flux", "NH4_concentration", "PO4_flux",
  "N2_flux_method_unverified", "NO3_flux", "NO2_flux", "NOx_flux",
  "O2_flux", "CH4_flux", "N2O_flux", "CO2_flux"
)
AXIS_TRANSFORM <- "identity"  # 默认与参考图相同的线性轴；可改为"pseudo_log"。
DPI <- 300
WIDTH_IN <- 16
POINT_SIZE_A <- 3.0  # A面板圆点直径，原为2.2
POINT_SIZE_C <- 2.5 # C面板圆点直径，原为1.5
OUTPUT_DIR <- "D:/2026/AA综述数据挖掘/outputs/figure2_R_20261029/results"

packages <- c("readxl", "stringi", "dplyr", "tidyr", "metafor", "clubSandwich",
              "ggplot2", "patchwork", "scales", "ragg", "jsonlite")
missing_packages <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages)) stop("请先运行 install.packages(c(",
  paste(sprintf('"%s"', missing_packages), collapse = ", "), "))")
suppressPackageStartupMessages({library(dplyr); library(tidyr); library(ggplot2); library(patchwork)})
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

endpoint_map <- c(
  "NH₄⁺ (µmol/L)" = "NH4_concentration",
  "O₂(µmol/L)" = "O2_concentration",
  "NOₓ (µmol/L)" = "NOx_concentration",
  "HPO₄²⁻ (µmol/L)" = "HPO4_concentration",
  "POC content (% DW)" = "POC_content",
  "PON content (% DW)" = "PON_content",
  "C:N ratio" = "CN_ratio",
  "NH₄⁺ Flux (μmol/m²/h)" = "NH4_flux",
  "PO₄³⁻ Flux (μmol/m²/h)" = "PO4_flux",
  "NO₃⁻ Flux (μmol/m²/h)" = "NO3_flux",
  "O₂ (μmol/m²/h)" = "O2_flux",
  "NO₂⁻ Flux (μmol/m²/h)" = "NO2_flux",
  "PO43⁻Flux (μmol/m²/h)" = "PO4_flux",
  "S(OH)4⁻ (μmol/m²/h)" = "Si_flux_label_check",
  "DIC (μmol/m²/h Dissolved Inorganic Carbon)" = "DIC_flux",
  "DIP (μmol/m²/h Issolved Inorganic Phosphorus)" = "DIP_flux",
  "NO₂⁻(µmol/L)" = "NO2_concentration",
  "NO₂⁻ (µmol/L)" = "NO2_concentration",
  "NO₃⁻ (µmol/L)" = "NO3_concentration",
  "O₂ Flux(µmol/m²/h)" = "O2_flux",
  "PO43⁻ (μmol/m²/h)" = "PO4_flux",
  "NOₓ Flux (μmol/m²/h)" = "NOx_flux",
  "DIN Flux (μmol/m²/h)" = "DIN_flux",
  "DON Flux (µmol/m²/h)" = "DON_flux",
  "TDN Flux (µmol/m²/h)" = "TDN_flux",
  "SRP（µmol/m²/h Soluble Reactive Phosphorus)" = "SRP_flux",
  "CO₂ Flux(µmol/m²/h)" = "CO2_flux",
  "NO₃⁻ Flux(µmol/m²/h)" = "NO3_flux",
  "CO2 Flux(μmol/m²/h)" = "CO2_flux",
  "CH4 Flux (μmol/m²/h)" = "CH4_flux",
  "N2O Flux (μmol/m²/h)" = "N2O_flux",
  "O2 Flux (μmol/m²/h)" = "O2_flux",
  "NO3⁻ Flux(µmol/m²/h)" = "NO3_flux",
  "N2 Flux(µmol/m²/h)" = "N2_flux_method_unverified",
  "NOₓ Flux (µmol/m²/h)" = "NOx_flux",
  "PO43- Flux (μmol/m²/h)" = "PO4_flux",
  "N2 Flux (μmol/m²/h)" = "N2_flux_method_unverified",
  "Total N (µmol/m²/h)" = "Total_N_flux_label_check",
  "Total C (%)" = "Total_C_content",
  "Total N (%)" = "Total_N_content",
  "DIN Flux (µmol/m2/h)" = "DIN_flux",
  "C%" = "Total_C_content",
  "N%" = "Total_N_content",
  "C/N ratio" = "CN_ratio",
  "CO₂ Flux (μmol/m²/h)" = "CO2_flux",
  "CH₄ Flux (μmol/m²/h)" = "CH4_flux",
  "Total organic carbon, TOC（%）" = "TOC_content",
  "Total nitrogen, TN（%）" = "TN_content",
  "O₂ Flux (μmol/m²/h)" = "O2_flux",
  "N₂O Flux (μmol/m²/h)" = "N2O_flux",
  "N₂ Flux (μmol/m²/h)" = "N2_flux_method_unverified",
  "H₂S（μM）" = "H2S_concentration",
  "NH₄⁺ (μM)" = "NH4_concentration",
  "PO₄³⁻ Flux(µmol/m²/h)" = "PO4_flux",
  "N2O Flux(µmol/m²/h)" = "N2O_flux",
  "N₂O Flux (µmol/m²/h)" = "N2O_flux",
  "CH₄ Flux (µmol/m²/h)" = "CH4_flux",
  "CO₂ Flux (µmol/m²/h)" = "CO2_flux",
  "NO₃⁻ (μM）" = "NO3_concentration",
  "NO2⁻ Flux(µmol/m²/h)" = "NO2_flux",
  "Phosphate (SRP)(µmol/m²/h)" = "SRP_flux",
  "NH₄⁺ Flux (µmol/m²/h)" = "NH4_flux",
  "NO₃⁻ Flux (µmol/m²/h)" = "NO3_flux",
  "POC concentration (mg/L)" = "POC_concentration",
  "PON concentration (mg/L)" = "PON_concentration",
  "N₂O Flux(µmol/m²/h)" = "N2O_flux",
  "ON organic nitrogen (ON, mass %)" = "ON_content",
  "OC organic carbon (OC, mass %)" = "OC_content",
  "OP (organic phosphorus (OP, μg g–1)" = "OP_content",
  "NH₄⁺ (μmol/L)" = "NH4_concentration",
  "NO2⁻(μmol/L)" = "NO2_concentration",
  "NO3⁻(μmol/L)" = "NO3_concentration",
  "PO43- (μmol/L)" = "PO4_concentration",
  "HCO3-(µmol/L)" = "HCO3_concentration",
  "CO32-(µmol/L)" = "CO3_concentration",
  "DOC（µmol/L Dissolved Organic Carbon）" = "DOC_concentration",
  "PON concentration(mg/L)" = "PON_concentration",
  "PP concentration(µg/L)" = "PP_concentration",
  "DON(μmol/L Dissolved Organic Nitrogen)" = "DON_concentration",
  "DOP(μmol/L Dissolved Organic Phosphorus)" = "DOP_concentration"
)
endpoint_labels <- c(
  "NH4_concentration" = "NH₄⁺ concentration",
  "O2_concentration" = "O₂ concentration",
  "NOx_concentration" = "NOₓ concentration",
  "HPO4_concentration" = "HPO₄²⁻ concentration (as labelled)",
  "POC_content" = "Particulate organic C content",
  "PON_content" = "Particulate organic N content",
  "CN_ratio" = "C:N ratio",
  "NH4_flux" = "NH₄⁺ flux",
  "PO4_flux" = "Phosphate flux (as labelled)",
  "NO3_flux" = "NO₃⁻ flux",
  "O2_flux" = "O₂ flux",
  "NO2_flux" = "NO₂⁻ flux",
  "Si_flux_label_check" = "Silicate-labelled flux (formula unverified)",
  "DIC_flux" = "Dissolved inorganic C flux",
  "DIP_flux" = "Dissolved inorganic P flux",
  "NO2_concentration" = "NO₂⁻ concentration",
  "NO3_concentration" = "NO₃⁻ concentration",
  "NOx_flux" = "NOₓ flux",
  "DIN_flux" = "Dissolved inorganic N flux",
  "DON_flux" = "Dissolved organic N flux",
  "TDN_flux" = "Total dissolved N flux",
  "SRP_flux" = "Soluble reactive P flux",
  "CO2_flux" = "CO₂ flux",
  "CH4_flux" = "CH₄ flux",
  "N2O_flux" = "N₂O flux",
  "N2_flux_method_unverified" = "Net N₂ exchange",
  "Total_N_flux_label_check" = "Total N areal rate (definition unverified)",
  "Total_C_content" = "Total C content",
  "Total_N_content" = "Total N content",
  "TOC_content" = "Total organic C content",
  "TN_content" = "Total N content (TN label)",
  "H2S_concentration" = "H₂S concentration",
  "POC_concentration" = "Particulate organic C concentration",
  "PON_concentration" = "Particulate organic N concentration",
  "ON_content" = "Organic N content",
  "OC_content" = "Organic C content",
  "OP_content" = "Organic P content",
  "PO4_concentration" = "Phosphate concentration (as labelled)",
  "HCO3_concentration" = "HCO₃⁻ concentration",
  "CO3_concentration" = "CO₃²⁻ concentration",
  "DOC_concentration" = "Dissolved organic C concentration",
  "PP_concentration" = "Particulate P concentration",
  "DON_concentration" = "Dissolved organic N concentration",
  "DOP_concentration" = "Dissolved organic P concentration"
)

numeric_clean <- function(x) {
  s <- stringi::stri_trans_nfkc(trimws(as.character(x)))
  s <- gsub("\u2212", "-", s, fixed = TRUE)
  thousands <- grepl("^[+-]?[0-9]{1,3}(,[0-9]{3})+(\\.[0-9]+)?$", s)
  s[thousands] <- gsub(",", "", s[thousands], fixed = TRUE)
  suppressWarnings(as.numeric(s))
}
write_csv <- function(x, name) {
  con <- file(file.path(OUTPUT_DIR, name), open = "w", encoding = "UTF-8")
  on.exit(close(con),add=TRUE)
  cat("\ufeff",file=con)
  write.table(x, con, sep = ",", row.names = FALSE,
              col.names = TRUE, na = "", qmethod = "double")
}

raw <- as.data.frame(readxl::read_excel(INPUT_FILE, sheet = SHEET, col_types = "text",
                                       .name_repair = "unique"))
required <- c("Study", "Shellfish group", "Study type", "Measurement index", "n.c", "m.c", "sd.c",
              "n.e", "m.e", "sd.e", "Publication ID", "Station", "Time")
if (length(setdiff(required, names(raw)))) stop("缺少字段：", paste(setdiff(required, names(raw)), collapse = ", "))
raw$source_excel_row <- seq_len(nrow(raw)) + 1L
raw <- raw[rowSums(!is.na(raw[required]) & raw[required] != "") > 0L, ]
title_key <- stringi::stri_trans_general(raw$Study, "Latin-ASCII")
title_key <- gsub("[^a-z0-9]", "", tolower(title_key))
group_map <- c(Oyster = "Oysters", Mussels = "Mussels", Clam = "Clams", Scallop = "Scallops")
dat <- data.frame(
  comparison_id = sprintf("RAW%04d", raw$source_excel_row),
  source_excel_row = raw$source_excel_row,
  publication_id_original = raw[["Publication ID"]],
  publication_cluster = sprintf("TITLE%03d", match(title_key, unique(title_key))),
  article_title = raw$Study,
  endpoint = unname(endpoint_map[raw[["Measurement index"]]]),
  measurement_label_original = raw[["Measurement index"]],
  bivalve_group = unname(group_map[raw[["Shellfish group"]]]),
  setting = raw[["Study type"]], site_original = raw$Station, time_original = raw$Time,
  n_c = numeric_clean(raw[["n.c"]]), mean_c = numeric_clean(raw[["m.c"]]), sd_c = numeric_clean(raw[["sd.c"]]),
  n_t = numeric_clean(raw[["n.e"]]), mean_t = numeric_clean(raw[["m.e"]]), sd_t = numeric_clean(raw[["sd.e"]])
)
if (anyNA(dat$endpoint)) stop("出现未映射的新指标，请先补充endpoint_map：",
  paste(unique(dat$measurement_label_original[is.na(dat$endpoint)]), collapse = "; "))
if (anyNA(dat$bivalve_group)) stop("出现未识别的贝类类群，请更新group_map。")
dat$numeric_ok <- with(dat, is.finite(n_c) & is.finite(n_t) & n_c >= 2 & n_t >= 2 &
  n_c == floor(n_c) & n_t == floor(n_t) & is.finite(mean_c) & is.finite(mean_t) &
  is.finite(sd_c) & is.finite(sd_t) & sd_c >= 0 & sd_t >= 0 & (sd_c > 0 | sd_t > 0))
dat$numeric_issue <- ifelse(dat$numeric_ok, "", "缺失或不合法的n、均值或SD；未补填")
dat$yi <- dat$vi <- NA_real_
calc <- metafor::escalc(measure = "SMD", m1i = mean_t, sd1i = sd_t, n1i = n_t,
  m2i = mean_c, sd2i = sd_c, n2i = n_c, data = dat[dat$numeric_ok, ], correct = TRUE, vtype = "LS")
dat$yi[dat$numeric_ok] <- calc$yi
dat$vi[dat$numeric_ok] <- calc$vi
write_csv(dat, "01_all_comparisons.csv")
write_csv(dat[!dat$numeric_ok, ], "02_invalid_numeric_records.csv")

# 固定指标顺序；不根据P值或效应量大小挑选/排序。
preferred <- c("NH4_flux", "NOx_flux", "NO3_flux", "NO2_flux", "DIN_flux", "DON_flux", "TDN_flux",
  "N2_flux_method_unverified", "PO4_flux", "SRP_flux", "DIP_flux", "Si_flux_label_check",
  "O2_flux", "DIC_flux", "Total_N_flux_label_check", "CO2_flux", "CH4_flux", "N2O_flux",
  "NH4_concentration", "NOx_concentration", "NO3_concentration", "NO2_concentration",
  "PO4_concentration", "HPO4_concentration", "O2_concentration", "H2S_concentration",
  "HCO3_concentration", "CO3_concentration", "DOC_concentration", "DON_concentration", "DOP_concentration",
  "POC_concentration", "PON_concentration", "PP_concentration", "POC_content", "PON_content",
  "OC_content", "ON_content", "OP_content", "TOC_content", "TN_content", "Total_C_content", "Total_N_content", "CN_ratio")
endpoint_order <- c(intersect(preferred, unique(dat$endpoint)), setdiff(unique(dat$endpoint), preferred))
if (!is.null(ENDPOINTS)) {
  if (!all(ENDPOINTS %in% endpoint_order)) stop("ENDPOINTS中有未知指标。")
  endpoint_order <- ENDPOINTS
}
groups <- if (GROUP_BY == "setting") c("Aquaculture", "Reef", "Mesocosm") else c("Oysters", "Mussels", "Clams", "Scallops")
if (!REFERENCE_GROUP %in% groups) stop("REFERENCE_GROUP不在分组列表中。")
input <- dat[dat$numeric_ok & dat$endpoint %in% endpoint_order, ]
input$group <- input[[GROUP_BY]]
input$cell <- factor(paste(input$endpoint, input$group, sep = "::"))
write_csv(input, "03_model_input.csv")

# 共同Group × Endpoint模型，只为有观测数据的组合建立固定效应列。
# 工作抽样协方差V为对角阵；两个随机截距分别表示出版物和逐比较剩余异质性。
# 这是透明的工作模型：未声称重建了共享对照/重复测量的真实抽样协方差。
# 两个异质性分量在各指标间共用；若改用指标特异结构，须重新拟合而不能只换图注。
message("Fitting common model: ", nrow(input), " records, ", nlevels(input$cell), " observed cells.")
model_file <- file.path(OUTPUT_DIR, "common_model.rds")
if (Sys.getenv("FIGURE_REUSE_MODEL") == "1" && file.exists(model_file)) {
  fit <- readRDS(model_file)
  stopifnot(isTRUE(all.equal(as.numeric(fit$yi), input$yi)),
    isTRUE(all.equal(as.numeric(fit$X),as.numeric(model.matrix(~0+cell,data=input)))))
} else {
  fit <- metafor::rma.mv(yi, V = vi, mods = ~ 0 + cell,
    random = ~ 1 | publication_cluster / comparison_id, data = input,
    method = "REML", test = "z", sparse = TRUE)
}
saveRDS(fit, file.path(OUTPUT_DIR, "common_model.rds"))
capture.output(summary(fit), file = file.path(OUTPUT_DIR, "model_summary.txt"))

cell_keys <- levels(input$cell)
p <- length(coef(fit))
newX <- diag(p)
colnames(newX) <- names(coef(fit))
pred <- predict(fit, newmods = newX, intercept = FALSE)
stopifnot(max(abs(as.numeric(pred$pred) - as.numeric(coef(fit)))) < 1e-8)
cell_results <- data.frame(cell = cell_keys, estimate = as.numeric(pred$pred),
  se = as.numeric(pred$se), ci_lower = as.numeric(pred$ci.lb), ci_upper = as.numeric(pred$ci.ub),
  pi_lower = as.numeric(pred$pi.lb), pi_upper = as.numeric(pred$pi.ub))
support <- input %>% group_by(endpoint, group) %>% summarise(
  n_records = n(), n_publication_clusters = n_distinct(publication_cluster), .groups = "drop")
cell_results <- cell_results %>% separate(cell, into = c("endpoint", "group"), sep = "::") %>%
  left_join(support, by = c("endpoint", "group")) %>% mutate(exploratory = n_publication_clusters <= 3)
write_csv(cell_results, "04_panel_AB_fitted_cells.csv")
coverage <- expand_grid(endpoint = endpoint_order, group = groups) %>%
  left_join(support, by = c("endpoint", "group")) %>%
  mutate(n_records = replace_na(n_records, 0L), n_publication_clusters = replace_na(n_publication_clusters, 0L))
write_csv(coverage, "05_group_support.csv")

cr2 <- tryCatch(clubSandwich::vcovCR(fit, cluster = input$publication_cluster, type = "CR2"),
  error = function(e) {message("CR2 unavailable: ", conditionMessage(e)); NULL})
contrast_list <- list()
for (ep in endpoint_order) for (gr in setdiff(groups, REFERENCE_GROUP)) {
  a <- match(paste(ep, gr, sep = "::"), cell_keys)
  b <- match(paste(ep, REFERENCE_GROUP, sep = "::"), cell_keys)
  out <- data.frame(endpoint = ep, other_group = gr, reference_group = REFERENCE_GROUP,
    estimate = NA_real_, se_model = NA_real_, ci_model_lower = NA_real_, ci_model_upper = NA_real_,
    p_model = NA_real_, se_cr2 = NA_real_, df_cr2 = NA_real_, ci_cr2_lower = NA_real_,
    ci_cr2_upper = NA_real_, p_cr2 = NA_real_, status = "missing group", cr2_status = "not estimable")
  if (!is.na(a) && !is.na(b)) {
    L <- matrix(0, nrow = 1, ncol = p); L[1,a] <- 1; L[1,b] <- -1
    est <- drop(L %*% coef(fit))
    se <- sqrt(drop(L %*% vcov(fit) %*% t(L)))
    out$estimate <- est; out$se_model <- se
    out$ci_model_lower <- est - qnorm(.975) * se
    out$ci_model_upper <- est + qnorm(.975) * se
    out$p_model <- 2 * pnorm(-abs(est / se)); out$status <- "estimable under working model"
    if (!is.null(cr2)) {
      tryCatch({
        test <- clubSandwich::Wald_test(fit, constraints = L, vcov = cr2, test = "HTZ")
        out$df_cr2 <- as.numeric(test$df_denom[1])
        out$se_cr2 <- sqrt(drop(L %*% cr2 %*% t(L)))
        if (!is.finite(out$df_cr2) || out$df_cr2 <= 0 || !is.finite(out$se_cr2) || out$se_cr2 <= 0) stop("CR2自由度或SE无效")
        critical <- qt(.975, df = out$df_cr2)
        out$ci_cr2_lower <- est - critical * out$se_cr2
        out$ci_cr2_upper <- est + critical * out$se_cr2
        out$p_cr2 <- as.numeric(test$p_val[1])
        out$cr2_status <- if (out$df_cr2 < 4) "low df (<4); exploratory" else "finite-sample CR2"
        if (!is.finite(critical)) out$cr2_status <- "unbounded CR2 interval; not drawn"
      }, error = function(e) {out$cr2_status <<- paste("unavailable:", conditionMessage(e))})
    }
  }
  contrast_list[[length(contrast_list) + 1L]] <- out
}
contrasts <- bind_rows(contrast_list)
family_n <- sum(is.finite(contrasts$estimate))
contrasts$p_model_holm <- contrasts$p_cr2_holm <- NA_real_
for (type in c("model", "cr2")) {
  ok <- is.finite(contrasts[[paste0("p_", type)]])
  contrasts[[paste0("p_",type,"_holm")]][ok] <- p.adjust(contrasts[[paste0("p_",type)]][ok], method = "holm", n = family_n)
}
write_csv(contrasts, "06_panel_C_contrasts.csv")

N <- length(endpoint_order)
height_in <- max(8, 2.8 + N * 0.56)
y_map <- setNames(rev(seq_len(N)), endpoint_order)
offsets <- setNames(seq(.33, -.33, length.out = length(groups)), groups)
# 新参考图的六色色板；当前四类贝类使用深蓝、珊瑚红、青绿、橙色。
PALETTE <- c(coral="#5381B1", pink="#F8C9C9", teal="#D3E2B7",
             yellow="#F4D26C", blue="#CFAFD4", orange="#F3AA63")
colors <- if (GROUP_BY == "setting") c(
  Aquaculture=unname(PALETTE["blue"]), Reef=unname(PALETTE["coral"]), Mesocosm=unname(PALETTE["yellow"])) else
    colors <- c(
      Oysters  = "#F8C9C9",  # 牡蛎：深蓝
      Mussels  = "#85B5B3",  # 贻贝：珊瑚红
      Clams    = "#5381B1",  # 蛤类：青绿
      Scallops = "#F3AA63"   # 扇贝：橙色
    )
plot_cells <- cell_results %>% mutate(y = unname(y_map[endpoint]) + unname(offsets[group]),
  support_label = paste0(n_publication_clusters, " / ", n_records),
  fontface = ifelse(exploratory, "bold", "plain"))
bands <- data.frame(y = seq_len(N))[seq_len(N) %% 2 == 0, , drop = FALSE]
label_values <- unname(endpoint_labels[endpoint_order])
label_values <- gsub(" \\(as labelled\\)", "", label_values)
label_values <- gsub("N₂-labelled flux \\(method unverified\\)", "N₂-labelled flux [method unverified]", label_values)
label_values <- vapply(label_values, function(s) paste(strwrap(s, width = 29), collapse = "\n"), character(1))
base_theme <- theme_classic(base_size = 11, base_family = "Arial") +
  theme(
    axis.text = element_text(size = 11, colour = "black"),  # 刻度、指标名、贝类名称
    axis.title = element_text(size = 12, colour = "black"), # 横轴标题
    axis.title.y = element_blank(),
    axis.ticks.y = element_blank(),
    axis.line.y = element_blank(),
    plot.title = element_text(size = 14, face = "bold", colour = "black"),
    plot.subtitle = element_text(size = 11, colour = "black"),
    plot.tag = element_text(size = 16, face = "bold", colour = "black"), # A、B、C
    plot.tag.position = "topleft",
    legend.position = "bottom",
    legend.text = element_text(size = 11, colour = "black"),
    legend.title = element_text(size = 12, colour = "black"),
    plot.margin = margin(8, 10, 8, 8)
  )
y_scale <- function(labels = FALSE) scale_y_continuous(limits = c(.4, N + .6), breaks = unname(y_map),
  labels = if (labels) label_values else NULL, expand = expansion(mult = 0))
x_scale <- function() {
  if (AXIS_TRANSFORM == "pseudo_log") scale_x_continuous(trans = scales::pseudo_log_trans(sigma = 1, base = 10),
    breaks = c(-1e6,-1e4,-1000,-100,-10,-1,0,1,10,100,1000,1e4,1e6),
    labels = scales::label_number(big.mark = ","), expand = expansion(mult = c(.05,.07))) else
    scale_x_continuous(expand = expansion(mult = c(.05,.07)))
}
stripe <- function() geom_rect(data = bands, aes(xmin=-Inf,xmax=Inf,ymin=y-.5,ymax=y+.5),
  inherit.aes = FALSE, fill = "#F6F7F8", color = NA)
axis_note <- if (AXIS_TRANSFORM == "pseudo_log") " (pseudo-log axis)" else ""

pA <- ggplot(plot_cells, aes(color=group)) + stripe() +
  geom_vline(xintercept=0, linewidth=.35, linetype="dashed", color="#666666") +
  geom_segment(aes(x=pi_lower,xend=pi_upper,y=y,yend=y), linewidth=.35, alpha=.6) +
  geom_segment(aes(x=ci_lower,xend=ci_upper,y=y,yend=y), linewidth=1.05) +
  geom_point(aes(x=estimate,y=y,fill=ifelse(exploratory,"white",group)), shape=21, size=POINT_SIZE_A, stroke=.7) +
  geom_text(aes(x=Inf,y=y,label=support_label,fontface=fontface), color="#555555", hjust=-.12, size=2.45, show.legend=FALSE) +
  scale_color_manual(values=colors, breaks=groups, name=NULL) +
  scale_fill_manual(values=c(colors,white="white"),guide="none") +
  y_scale(TRUE) + x_scale() + coord_cartesian(clip="off") +
  labs(title="Fitted response profiles", subtitle="Thick: 95% CI; thin: 95% PI; right: J / k",
       x=paste0("Fitted Hedges' g",axis_note),tag="A") + base_theme +
  theme(plot.margin=margin(8,16,8,8),legend.position="bottom") +
  guides(color=guide_legend(override.aes=list(linewidth=1,shape=16),nrow=1))

heat <- coverage %>% left_join(cell_results, by=c("endpoint","group"), suffix=c("_support","")) %>%
  mutate(y=unname(y_map[endpoint]), group=factor(group,levels=groups),
    value_label=ifelse(is.na(estimate),"—",paste0(ifelse(abs(estimate)>=100,sprintf("%.0f",estimate),sprintf("%.2f",estimate)),
                                                ifelse(!is.na(exploratory)&exploratory,"*",""))))
max_abs <- max(abs(heat$estimate),na.rm=TRUE)
pB <- ggplot(heat,aes(x=group,y=y,fill=estimate)) +
  geom_tile(color="white",linewidth=.35,height=.98) +
  geom_text(aes(label=value_label),size=2.65,color="#242424") +
  scale_fill_gradient2(
    low      = "#FDB3A1",  # 负值颜色
    mid      = "#FBFAFE",  # 零值附近颜色
    high     = "#5381B1",  # 正值颜色
    midpoint = 0,
    limits   = c(-max_abs, max_abs),
    na.value = "#EAECEF",  # 无数据组合的颜色
    name     = "Fitted g"
  ) +
  scale_x_discrete(drop=FALSE,expand=expansion(add=.05)) + y_scale() +
  labs(title="Fitted effect-size map",subtitle="* J = 1–3; grey = no data",x="Bivalve group",tag="B") +
  base_theme + theme(axis.text.x=element_text(size=8,angle=0),axis.line=element_blank(),
    axis.ticks=element_blank(),legend.position="bottom",legend.key.width=unit(13,"mm"),plot.margin=margin(8,0,8,8)) +
  guides(fill=guide_colorbar(direction="horizontal",barwidth=unit(35,"mm"),barheight=unit(3,"mm"),title.position="top"))
if (GROUP_BY == "setting") pB <- pB + labs(x="Study setting")

c_offsets <- setNames(seq(.28,-.28,length.out=length(setdiff(groups,REFERENCE_GROUP))),setdiff(groups,REFERENCE_GROUP))
c_model <- contrasts %>% filter(is.finite(estimate)) %>% transmute(endpoint,group=other_group,estimate,
  lower=ci_model_lower,upper=ci_model_upper,method="Conventional",df_cr2,
  y=unname(y_map[endpoint])+unname(c_offsets[other_group])+.07)
c_cr2 <- contrasts %>% filter(is.finite(estimate),is.finite(ci_cr2_lower),is.finite(ci_cr2_upper)) %>%
  transmute(endpoint,group=other_group,estimate,lower=ci_cr2_lower,upper=ci_cr2_upper,method="CR2",df_cr2,
    y=unname(y_map[endpoint])+unname(c_offsets[other_group])-.07)
c_plot <- bind_rows(c_model,c_cr2)
no_c <- data.frame(endpoint=setdiff(endpoint_order,unique(c_model$endpoint))) %>% mutate(y=unname(y_map[endpoint]))
pC <- ggplot(c_plot,aes(color=group)) + stripe() +
  geom_vline(xintercept=0,linetype="dashed",linewidth=.35,color="#666666") +
  geom_segment(aes(x=lower,xend=upper,y=y,yend=y),linewidth=.55) +
  geom_point(aes(x=estimate,y=y,shape=method),fill="white",size=POINT_SIZE_C,stroke=.65) +
  geom_text(data=no_c,aes(x=-Inf,y=y,label="Not estimable"),hjust=-.08,inherit.aes=FALSE,color="#888888",size=2.5) +
  scale_color_manual(values=colors,guide="none") +
  scale_shape_manual(values=c(Conventional=16,CR2=21),name=NULL) + y_scale() + x_scale() +
  labs(title="Between-group contrasts",subtitle=paste0("Group − ",REFERENCE_GROUP,"; 95% confidence intervals"),
       x=paste0("Difference in Hedges' g",axis_note),tag="C") + base_theme +
  guides(shape=guide_legend(override.aes=list(color="#444444"),nrow=1))

caption <- paste0("Exploratory reconstruction from the extraction table. J = title-normalized publication clusters; k = comparison records. ",
  "J is not a verified count of independent experiments.\n",
  "A: open circles and bold counts indicate J = 1–3. B repeats the fitted means from A. C: colors identify groups; solid = conventional, open = CR2.\n",
  "SD labels, independent n, treatment definitions, flux directions and within-study sampling covariance require source verification. ",
  "The working model shares heterogeneity components across endpoints.\n",
  "Intervals are pointwise 95% intervals; Holm-adjusted P values and CR2 degrees of freedom are in the source tables. ",
  "Unavailable/unbounded CR2 intervals are omitted and explicitly recorded; no missing group is imputed.")
pABC <- (pA | pB | pC) + plot_layout(widths=c(1.65,.95,1.35)) +
  plot_annotation(caption=caption,theme=theme(plot.caption=element_text(size=8,hjust=0,lineheight=1.15),
                                             plot.margin=margin(8,12,8,8)))

# 可选的几何核查。附带辅助文件存在时，在最终导出前执行；用户只运行主脚本也能绘图。
script_arg <- grep("^--file=",commandArgs(FALSE),value=TRUE)
script_dir <- if(length(script_arg)) dirname(normalizePath(sub("^--file=","",script_arg[1]),winslash="/")) else dirname(OUTPUT_DIR)
alignment_helper <- file.path(script_dir,"panel_alignment.R")
alignment_auditor <- file.path(script_dir,"audit_panel_alignment.py")
if(file.exists(alignment_helper) && file.exists(alignment_auditor) && nzchar(Sys.which("python"))) {
  source(alignment_helper,encoding="UTF-8")
  require_patchwork_panel_alignment(pABC,
    manifest_path=file.path(OUTPUT_DIR,"panel_layout.json"),report_path=file.path(OUTPUT_DIR,"panel_alignment.json"),
    width_in=WIDTH_IN,height_in=height_in,panel_ids=c("A","B","C"),row_groups=list(c("A","B","C")),
    exemptions=list(list(panels=c("A","B","C"),checks="panel-width",
      reason="Forest, heatmap and contrast panels require different widths for their distinct evidence roles.")),
    audit_script=alignment_auditor,python=Sys.which("python"),strict=TRUE)
}

stem <- file.path(OUTPUT_DIR,"Figure2_ABC")
ggsave(paste0(stem,".pdf"),pABC,device=grDevices::cairo_pdf,width=WIDTH_IN,height=height_in,units="in",limitsize=FALSE,bg="white")
ggsave(paste0(stem,".png"),pABC,device=ragg::agg_png,width=WIDTH_IN,height=height_in,units="in",dpi=DPI,limitsize=FALSE,bg="white")
ggsave(paste0(stem,".tiff"),pABC,device=ragg::agg_tiff,width=WIDTH_IN,height=height_in,units="in",dpi=DPI,
       compression="lzw",limitsize=FALSE,bg="white")

notes <- c(
  sprintf("原表%d行；数值有效%d行；数值无效%d行；实际模型输入%d行；%d个指标、%d个有数据的组×指标组合。",
    nrow(dat),sum(dat$numeric_ok),sum(!dat$numeric_ok),nrow(input),N,nrow(cell_results)),
  sprintf("分组：%s；对比参考组：%s；Holm调整族：%d个有两组数据的对比。",GROUP_BY,REFERENCE_GROUP,family_n),
  "无数值效应量筛选。ENDPOINTS非空时只使用该显式列表；全部记录仍保存在01_all_comparisons.csv。",
  "原始sd列按SD使用，独立两组SMD；未将技术重复识别为独立n。来源资格、方向及误差类型尚待原文核实。",
  "同题名仅归并出版物键；未声称排除了不同论文复用同一批数据。没有将时间或站点编码伪装为已证实独立实验。",
  "随机效应：出版物截距+逐比较剩余异质性；共同Group×Endpoint固定效应；V使用vi对角工作矩阵。",
  "CR2只更换同一拟合对比的SE与有限样本推断，不改变固定效应系数，也不恢复未报告的真实抽样协方差。",
  "PI为工作模型下新出版物、新逐比较真实效应的预测区间，不是观测值预测区间。",
  "J<=3只作为探索性标记；J>=4不保证可靠。低CR2自由度在结果表明确标注。",
  "PO4、SRP、DIP分列；净N2/反硝化方法不从N2标签推断；浓度、通量、含量分别建格。",
  "图中坐标变换仅改变显示间距，刻度和结果表仍为原始g；未变换数据后重新拟合模型。",
  "（Viechtbauer.，2010）；（Pustejovsky & Tipton.，2018）。",
  "Viechtbauer, W., (2010). Conducting meta-analyses in R with the metafor package. Journal of Statistical Software, 36(3), 1–48. https://doi.org/10.18637/jss.v036.i03",
  "Pustejovsky, J. E., Tipton, E., (2018). Small-sample methods for cluster-robust variance estimation and hypothesis testing in fixed effects models. Journal of Business & Economic Statistics, 36(4), 672–683. https://doi.org/10.1080/07350015.2016.1247004"
)
writeLines(enc2utf8(notes),file.path(OUTPUT_DIR,"使用与统计说明.txt"),useBytes=TRUE)
capture.output(sessionInfo(),file=file.path(OUTPUT_DIR,"sessionInfo.txt"))
message("完成：",stem,".png / .tiff / .pdf")
