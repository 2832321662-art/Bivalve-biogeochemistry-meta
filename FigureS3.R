# 主分析森林图。Excel 放在其他目录时，修改下面的完整路径。
file_path <- "D:/2026/AA综述数据挖掘/森林图用primary_input.xlsx"
sheet_name <- "Merge"

# 每个点是一个文献 × 结局 × 贝类类群 × 研究场景的聚合单元。

required_packages <- c(
  "readxl", "dplyr", "tidyr", "stringr", "readr", "ggplot2",
  "metafor", "tibble", "svglite", "ragg"
)

missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0L) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}
unavailable_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(unavailable_packages) > 0L) {
  stop("缺少所需 R 包：", paste(unavailable_packages, collapse = ", "))
}

min_studies <- 3L

# NULL 绘制全部达到合并门槛的结局。也可指定显示名称，例如 c("NH4 flux", "Net N2 flux")。
indicators_to_plot <- NULL
output_index_start <- 1L
make_all_indicator_overview <- TRUE
overview_ncol <- 3L

# 四类贝类形状：三角形、正方形、菱形、圆形。
shape_values <- c(
  "Mussels" = 17,
  "Scallop" = 15,
  "Clam"    = 18,
  "Oyster"  = 16
)

# 三类 Study type 的颜色（色盲友好配色）。
study_type_colors <- c(
  "Aquaculture" = "#EFA68A",
  "Reef"        = "#6E9FD1",
  "Mesocosm"    = "#63BFAE"
)

if (!file.exists(file_path)) {
  stop("找不到 Excel：", file_path, "\n请把脚本开头的 file_path 改为 Excel 的实际完整路径。")
}
file_path <- normalizePath(file_path, winslash = "/", mustWork = TRUE)
output_dir <- "D:/2026/AA综述数据挖掘/outputs/Figure3-forest plots/results"

available_sheets <- readxl::excel_sheets(file_path)
if (!sheet_name %in% available_sheets) {
  stop("找不到工作表 ", sheet_name, "。当前工作表为 ", paste(available_sheets, collapse = ", "))
}

# 仅格式化图题，分析使用原来的指标键。
format_indicator_plotmath <- function(labels) {
  labels <- as.character(labels)
  chemistry <- c(
    NH4 = 'NH[4]^"+"',
    NO2 = 'NO[2]^"-"',
    NO3 = 'NO[3]^"-"',
    NOx = "NO[x]",
    CH4 = "CH[4]",
    CO2 = "CO[2]",
    N2O = "N[2]*O",
    O2 = "O[2]"
  )
  prefix <- sub(" .*", "", labels)
  plot_labels <- encodeString(labels, quote = '"')
  is_chemical <- prefix %in% names(chemistry)
  descriptor <- sub("^[^ ]+ ", "", labels[is_chemical])
  plot_labels[is_chemical] <- paste(
    chemistry[prefix[is_chemical]],
    encodeString(descriptor, quote = '"'),
    sep = "~",
    recycle0 = TRUE
  )
  plot_labels[labels == "Net N2 flux"] <- '"Net"~N[2]~"exchange"'
  plot_labels[labels == "Reactive-P flux"] <- '"Reactive-P flux"~"("*PO[4]^"3-"*"/SRP/DIP)"'
  plot_labels[labels == "PO4 concentration"] <- 'PO[4]^"3-"*"/"*HPO[4]^"2-"~"concentration"'
  paste0("bold(", plot_labels, ")")
}

format_p <- function(p, label = "KH P") {
  dplyr::case_when(
    is.na(p) ~ paste(label, "= NA"),
    p < 0.001 ~ paste(label, "< 0.001"),
    TRUE ~ paste(label, "=", sprintf("%.3f", p))
  )
}

format_fdr_p <- function(p) {
  format_p(p, "BH-adjusted KH P")
}

safe_file_name <- function(x) {
  y <- iconv(x, from = "", to = "ASCII//TRANSLIT")
  y[is.na(y)] <- x[is.na(y)]
  y <- gsub("[^A-Za-z0-9_-]+", "_", y)
  y <- gsub("_+", "_", y)
  y <- gsub("^_|_$", "", y)
  ifelse(nchar(y) == 0, "indicator", y)
}

fit_random_effects <- function(d, minimum_k = min_studies) {
  k <- nrow(d)
  n_publications <- dplyr::n_distinct(d$publication_key)

  if (k < minimum_k) {
    return(tibble::tibble(
      k = k, n_publications = n_publications,
      pooled_g = NA_real_, ci_lb = NA_real_, ci_ub = NA_real_,
      p_value = NA_real_, tau2 = NA_real_, I2 = NA_real_,
      method = NA_character_, status = paste0("Skipped: k < ", minimum_k)
    ))
  }

  fit <- tryCatch(
    metafor::rma.uni(
      yi = d$yi,
      vi = d$vi,
      method = "SJ",
      test = "knha"
    ),
    error = function(e) NULL
  )

  if (is.null(fit)) {
    return(tibble::tibble(
      k = k, n_publications = n_publications,
      pooled_g = NA_real_, ci_lb = NA_real_, ci_ub = NA_real_,
      p_value = NA_real_, tau2 = NA_real_, I2 = NA_real_,
      method = "SJ + knha", status = "Model failed"
    ))
  }

  tibble::tibble(
    k = k, n_publications = n_publications,
    pooled_g = as.numeric(fit$b),
    ci_lb = as.numeric(fit$ci.lb),
    ci_ub = as.numeric(fit$ci.ub),
    p_value = as.numeric(fit$pval),
    tau2 = as.numeric(fit$tau2),
    I2 = as.numeric(fit$I2),
    method = "Sidik-Jonkman + Hartung-Knapp",
    status = "OK"
  )
}

# 读取已筛选的主分析输入，保留结局编码与文献 ID。
key_cols <- c("publication_key", "response", "shellfish_group", "setting")
metadata_cols <- c("comparison_id", key_cols, "authors", "publication_year_verified")
numeric_cols <- c("n_c", "mean_c", "sd_c", "n_t", "mean_t", "sd_t", "yi", "vi")
header <- names(readxl::read_excel(file_path, sheet = sheet_name, n_max = 0))
missing_cols <- setdiff(c(metadata_cols, numeric_cols), header)
if (length(missing_cols) > 0L) {
  stop("主分析工作表缺少列：", paste(missing_cols, collapse = ", "))
}

# 同一列中可能混有 Excel 数值和数字文本。按单元格读取后再转为数值。
col_types <- rep("skip", length(header))
col_types[header %in% metadata_cols] <- "text"
col_types[header %in% numeric_cols] <- "list"
dat_es <- readxl::read_excel(file_path, sheet = sheet_name, col_types = col_types) |>
  dplyr::mutate(
    dplyr::across(dplyr::all_of(metadata_cols), stringr::str_trim),
    dplyr::across(
      dplyr::all_of(numeric_cols),
      ~ vapply(.x, function(value) {
        if (length(value) == 0L) return(NA_real_)
        suppressWarnings(as.numeric(value))
      }, numeric(1))
    )
  )

if (nrow(dat_es) == 0L) {
  stop("主分析工作表没有数据。")
}
if (any(vapply(dat_es[metadata_cols], function(x) any(is.na(x) | x == ""), logical(1)))) {
  stop("主分析工作表的比较 ID、文献、结局、类群、场景或引文信息存在缺失。")
}
if (anyDuplicated(dat_es$comparison_id)) {
  stop("主分析工作表存在重复的 comparison_id。")
}
if (any(!dat_es$shellfish_group %in% names(shape_values)) ||
    any(!dat_es$setting %in% names(study_type_colors))) {
  stop("主分析工作表存在无法识别的贝类类群或研究场景。")
}

invalid <- rowSums(!is.finite(as.matrix(dat_es[numeric_cols]))) > 0L |
  dat_es$n_c <= 1 | dat_es$n_t <= 1 |
  dat_es$n_c != floor(dat_es$n_c) | dat_es$n_t != floor(dat_es$n_t) |
  dat_es$sd_c <= 0 | dat_es$sd_t <= 0 | dat_es$vi <= 0
if (any(invalid)) {
  stop("下列比较的数值无效：", paste(head(dat_es$comparison_id[invalid], 10L), collapse = ", "))
}

# 用两组统计量复核表内的 Hedges' g 与方差，并用核对通过的原列进行聚合。
checked_es <- metafor::escalc(
  measure = "SMD",
  m1i = dat_es$mean_t, sd1i = dat_es$sd_t, n1i = dat_es$n_t,
  m2i = dat_es$mean_c, sd2i = dat_es$sd_c, n2i = dat_es$n_c,
  vtype = "LS", correct = TRUE
)
effect_mismatch <- !is.finite(checked_es$yi) | !is.finite(checked_es$vi) |
  abs(checked_es$yi - dat_es$yi) >= 1e-8 |
  abs(checked_es$vi - dat_es$vi) >= 1e-7
if (any(effect_mismatch)) {
  stop(
    "下列比较的 yi/vi 与两组统计量不一致：",
    paste(head(dat_es$comparison_id[effect_mismatch], 10L), collapse = ", ")
  )
}

study_es <- dat_es |>
  dplyr::mutate(
    study_label = paste0(sub(";.*$", "", authors), " (", publication_year_verified, ")")
  ) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(key_cols))) |>
  dplyr::summarise(
    study_label = dplyr::first(study_label),
    pooled_yi = sum(yi / vi) / sum(1 / vi),
    pooled_vi = 1 / sum(1 / vi),
    n_raw_rows = dplyr::n(),
    .groups = "drop"
  ) |>
  dplyr::rename(study_type = setting, yi = pooled_yi, vi = pooled_vi) |>
  dplyr::mutate(
    study_id = paste(publication_key, response, shellfish_group, study_type, sep = " | "),
    indicator = dplyr::recode(
      response,
      PO4_flux = "Reactive-P flux",
      N2_flux = "Net N2 flux",
      .default = stringr::str_replace_all(response, "_", " ")
    ),
    ci_lb = yi - stats::qnorm(0.975) * sqrt(vi),
    ci_ub = yi + stats::qnorm(0.975) * sqrt(vi)
  )

dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
readr::write_csv(study_es, file.path(output_dir, "study_level_effect_sizes.csv"))

analysis_configuration <- tibble::tibble(
  item = c(
    "input_file", "sheet", "n_comparisons", "n_publications", "n_analytical_units",
    "n_outcomes", "aggregation", "model", "p_adjustment", "minimum_k"
  ),
  value = c(
    file_path, sheet_name, nrow(dat_es), dplyr::n_distinct(dat_es$publication_key),
    nrow(study_es), dplyr::n_distinct(study_es$response),
    paste(key_cols, collapse = " x "), "Sidik-Jonkman + Knapp-Hartung",
    "BH across fitted overall outcomes", min_studies
  )
)
readr::write_csv(analysis_configuration, file.path(output_dir, "analysis_configuration.csv"))

# -------------------- 总体、贝类类群与研究场景 Meta 分析 --------------------
meta_summary <- study_es |>
  dplyr::group_by(indicator) |>
  dplyr::group_modify(~ fit_random_effects(.x, minimum_k = min_studies)) |>
  dplyr::ungroup()

fitted <- which(meta_summary$status == "OK" & is.finite(meta_summary$p_value))
meta_summary$p_fdr <- NA_real_
meta_summary$p_fdr[fitted] <- stats::p.adjust(meta_summary$p_value[fitted], method = "BH")

meta_summary <- meta_summary |>
  dplyr::mutate(
    ci_half_width = (ci_ub - ci_lb) / 2,
    annotation = dplyr::if_else(
      status == "OK",
      paste0(
        "g = ", sprintf("%.3f", pooled_g),
        "\n95% CI = [", sprintf("%.3f", ci_lb),
        ", ", sprintf("%.3f", ci_ub), "]",
        "\n", format_p(p_value),
        "\n", format_fdr_p(p_fdr)
      ),
      status
    )
  )

readr::write_csv(
  meta_summary,
  file.path(output_dir, "meta_analysis_summary_all_shellfish.csv")
)

meta_summary_by_group <- study_es |>
  dplyr::group_by(indicator, shellfish_group) |>
  dplyr::group_modify(~ fit_random_effects(.x, minimum_k = min_studies)) |>
  dplyr::ungroup()

readr::write_csv(
  meta_summary_by_group,
  file.path(output_dir, "meta_analysis_summary_by_shellfish_group.csv")
)

meta_summary_by_study_type <- study_es |>
  dplyr::group_by(indicator, study_type) |>
  dplyr::group_modify(~ fit_random_effects(.x, minimum_k = min_studies)) |>
  dplyr::ungroup()

readr::write_csv(
  meta_summary_by_study_type,
  file.path(output_dir, "meta_analysis_summary_by_study_type.csv")
)

group_counts <- study_es |>
  dplyr::count(indicator, shellfish_group, name = "k_studies") |>
  tidyr::complete(
    indicator,
    shellfish_group = names(shape_values),
    fill = list(k_studies = 0L)
  ) |>
  dplyr::arrange(indicator, match(shellfish_group, names(shape_values)))

readr::write_csv(
  group_counts,
  file.path(output_dir, "study_counts_by_indicator_and_group.csv")
)

study_type_counts <- study_es |>
  dplyr::count(indicator, study_type, name = "k_studies") |>
  tidyr::complete(
    indicator,
    study_type = names(study_type_colors),
    fill = list(k_studies = 0L)
  ) |>
  dplyr::arrange(indicator, match(study_type, names(study_type_colors)))

readr::write_csv(
  study_type_counts,
  file.path(output_dir, "study_counts_by_indicator_and_study_type.csv")
)

# -------------------- 每个指标单独作图 --------------------
valid_indicators <- meta_summary |>
  dplyr::filter(status == "OK") |>
  dplyr::pull(indicator)

if (!is.null(indicators_to_plot)) {
  valid_indicators <- intersect(valid_indicators, indicators_to_plot)
}

if (length(valid_indicators) == 0) {
  stop(
    "没有指标达到作图条件。",
    "\n请查看 meta_analysis_summary_all_shellfish.csv 和 study_counts_by_indicator_and_group.csv。"
  )
}

make_indicator_plot <- function(indicator_name) {
  d <- study_es |>
    dplyr::filter(indicator == indicator_name) |>
    dplyr::mutate(
      shellfish_group = factor(
        shellfish_group,
        levels = names(shape_values)
      ),
      study_type = factor(
        study_type,
        levels = names(study_type_colors)
      )
    ) |>
    dplyr::arrange(study_type, shellfish_group, yi) |>
    dplyr::mutate(
      display_label = stringr::str_trunc(study_label, width = 68),
      display_label = make.unique(display_label),
      display_label = factor(display_label, levels = rev(display_label))
    )

  s <- meta_summary |>
    dplyr::filter(indicator == indicator_name)

  shellfish_counts_text <- group_counts |>
    dplyr::filter(indicator == indicator_name) |>
    dplyr::mutate(text = paste0(shellfish_group, " = ", k_studies)) |>
    dplyr::pull(text) |>
    paste(collapse = "; ")

  study_type_counts_text <- study_type_counts |>
    dplyr::filter(indicator == indicator_name) |>
    dplyr::mutate(text = paste0(study_type, " = ", k_studies)) |>
    dplyr::pull(text) |>
    paste(collapse = "; ")

  annotation_y <- levels(d$display_label)[length(levels(d$display_label))]

  p <- ggplot2::ggplot(d) +
    ggplot2::geom_vline(
      xintercept = 0,
      linewidth = 0.55,
      colour = "black"
    ) +
    ggplot2::geom_vline(
      xintercept = s$pooled_g,
      linetype = "dashed",
      linewidth = 0.55,
      colour = "black"
    ) +
    ggplot2::geom_segment(
      ggplot2::aes(
        x = ci_lb,
        xend = ci_ub,
        y = display_label,
        yend = display_label
      ),
      linewidth = 0.55,
      colour = "black"
    ) +
    ggplot2::geom_point(
      ggplot2::aes(
        x = yi,
        y = display_label,
        shape = shellfish_group,
        colour = study_type
      ),
      size = 5,
      stroke = 1
    )+
    ggplot2::annotate(
      "text",
      x = Inf,
      y = annotation_y,
      label = s$annotation,
      hjust = 1.05,
      vjust = 1.05,
      size = 3.5,
      lineheight = 1.05,
      fontface = "bold"
    ) +
    ggplot2::scale_shape_manual(
      values = shape_values,
      limits = names(shape_values),
      drop = FALSE
    ) +
    ggplot2::scale_colour_manual(
      values = study_type_colors,
      limits = names(study_type_colors),
      drop = FALSE
    ) +
    ggplot2::labs(
      title = parse(text = format_indicator_plotmath(indicator_name)),
      subtitle = NULL,
      x = "Effect size (Hedges' g)",
      y = NULL,
      shape = "Shellfish group",
      colour = "Study type"
    ) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::theme_classic(base_size = 11, base_family = "sans") +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = 14),
      plot.subtitle = ggplot2::element_text(size = 9),
      axis.text.y = ggplot2::element_text(size = 8.5, colour = "black"),
      axis.text.x = ggplot2::element_text(colour = "black"),
      legend.position = "bottom",
      legend.title = ggplot2::element_text(face = "bold"),
      plot.margin = ggplot2::margin(8, 24, 8, 8)
    )

  list(plot = p, k = nrow(d))
}

pdf_device <- if (capabilities("cairo")) grDevices::cairo_pdf else grDevices::pdf

plot_index <- seq_along(valid_indicators)
for (i in plot_index) {
  indicator_name <- valid_indicators[[i]]
  result <- make_indicator_plot(indicator_name)

  file_stem <- paste0(
    sprintf("%03d", output_index_start + i - 1), "_",
    safe_file_name(indicator_name)
  )

  plot_height <- max(4.8, min(22, 2.8 + 0.34 * result$k))

  ggplot2::ggsave(
    filename = file.path(output_dir, paste0(file_stem, ".png")),
    plot = result$plot,
    width = 10.5,
    height = plot_height,
    dpi = 600,
    bg = "white",
    limitsize = FALSE
  )

  ggplot2::ggsave(
    filename = file.path(output_dir, paste0(file_stem, ".tiff")),
    plot = result$plot,
    width = 10.5,
    height = plot_height,
    dpi = 600,
    device = ragg::agg_tiff,
    bg = "white",
    limitsize = FALSE
  )

  ggplot2::ggsave(
    filename = file.path(output_dir, paste0(file_stem, ".svg")),
    plot = result$plot,
    width = 10.5,
    height = plot_height,
    device = svglite::svglite,
    bg = "white",
    limitsize = FALSE
  )

  ggplot2::ggsave(
    filename = file.path(output_dir, paste0(file_stem, ".pdf")),
    plot = result$plot,
    width = 10.5,
    height = plot_height,
    device = pdf_device,
    bg = "white",
    limitsize = FALSE
  )
}

# -------------------- 达到合并门槛的指标总图 --------------------
if (make_all_indicator_overview) {
  overview_dat <- study_es |>
    dplyr::filter(indicator %in% valid_indicators) |>
    dplyr::mutate(
      shellfish_group = factor(
        shellfish_group,
        levels = names(shape_values)
      ),
      study_type = factor(
        study_type,
        levels = names(study_type_colors)
      )
    ) |>
    dplyr::arrange(indicator, study_type, shellfish_group, yi) |>
    dplyr::group_by(indicator) |>
    dplyr::mutate(
      local_order = dplyr::row_number(),
      short_label = stringr::str_trunc(study_label, width = 44),
      y_key = paste(indicator, sprintf("%04d", local_order), short_label, sep = "___")
    ) |>
    dplyr::ungroup()

  overview_dat$y_key <- factor(
    overview_dat$y_key,
    levels = rev(unique(overview_dat$y_key))
  )

  overview_summary <- meta_summary |>
    dplyr::filter(indicator %in% valid_indicators, status == "OK")

  overview_plot <- ggplot2::ggplot(overview_dat) +
    ggplot2::geom_vline(
      xintercept = 0,
      linewidth = 0.4,
      colour = "black"
    ) +
    ggplot2::geom_vline(
      data = overview_summary,
      ggplot2::aes(xintercept = pooled_g),
      inherit.aes = FALSE,
      linetype = "dashed",
      linewidth = 0.45,
      colour = "black"
    ) +
    ggplot2::geom_segment(
      ggplot2::aes(
        x = ci_lb,
        xend = ci_ub,
        y = y_key,
        yend = y_key
      ),
      linewidth = 0.42,
      colour = "black"
    ) +
    ggplot2::geom_point(
      ggplot2::aes(
        x = yi,
        y = y_key,
        shape = shellfish_group,
        colour = study_type
      ),
      size = 2.5,
      stroke = 0.6
    ) +
    ggplot2::facet_wrap(
      ~ indicator,
      scales = "free",
      ncol = overview_ncol,
      labeller = ggplot2::as_labeller(
        format_indicator_plotmath,
        default = ggplot2::label_parsed
      )
    ) +
    ggplot2::scale_y_discrete(
      labels = function(x) sub("^.*___[0-9]+___", "", x)
    ) +
    ggplot2::scale_shape_manual(
      values = shape_values,
      limits = names(shape_values),
      drop = FALSE
    ) +
    ggplot2::scale_colour_manual(
      values = study_type_colors,
      limits = names(study_type_colors),
      drop = FALSE
    ) +
    ggplot2::labs(
      title = "Bivalve effects for outcomes with pooled estimates",
      subtitle = "Each panel shows a separate random-effects model. Each point is an analytical unit.",
      x = "Effect size (Hedges' g)",
      y = NULL,
      shape = "Shellfish group",
      colour = "Study type"
    ) +
    ggplot2::theme_classic(base_size = 9, base_family = "sans") +
    ggplot2::theme(
      strip.text = ggplot2::element_text(face = "bold", size = 10),
      axis.text.y = ggplot2::element_text(size = 6.8, colour = "black"),
      axis.text.x = ggplot2::element_text(size = 7.5, colour = "black"),
      legend.position = "bottom",
      plot.title = ggplot2::element_text(face = "bold", size = 15),
      panel.spacing = grid::unit(1.0, "lines")
    )

  n_panels <- length(valid_indicators)
  overview_height <- max(7, 4.4 * ceiling(n_panels / overview_ncol))

  ggplot2::ggsave(
    filename = file.path(output_dir, "ALL_INDICATORS_faceted_overview.pdf"),
    plot = overview_plot,
    width = 16,
    height = overview_height,
    device = pdf_device,
    bg = "white",
    limitsize = FALSE
  )

  # 若以后恢复总图，也按不低于 300 dpi 导出。
  ggplot2::ggsave(
    filename = file.path(output_dir, "ALL_INDICATORS_faceted_overview.png"),
    plot = overview_plot,
    width = 16,
    height = overview_height,
    dpi = 300,
    bg = "white",
    limitsize = FALSE
  )
}

message("Finished. Files are in: ", normalizePath(output_dir, winslash = "/", mustWork = FALSE))
message("有效指标数量：", length(valid_indicators))
message("Study type 配色：Aquaculture = peach; Reef = blue; Mesocosm = teal-green")
message("主分析比较数：", nrow(dat_es), "。文献来源数：", dplyr::n_distinct(dat_es$publication_key), "。聚合单元数：", nrow(study_es))
message("总体 P 与校正 P 使用 Knapp-Hartung 推断。S4 的 CR2 检验结果由 recompute.R 单独生成。")
