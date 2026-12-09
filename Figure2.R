# ============================================================
# 完整版：Figure 2 山脊森林图（R单文件，2026-11-02）
# 包含：数据核对、效应量复算、聚合、SJ/KH模型、BH/CR2、绘图、导出、几何检查。
# 仅需本文件和 manuscript_primary.xlsx；不再需要其他R/Python辅助文件。
# 修改下面 BASE_DIR 为本R文件和Excel所在文件夹，然后运行全部代码。
# 图像只生成 PNG、TIFF、PDF。密度按每个结局×贝类类群至少3个单元绘制。
# ============================================================
if (.Platform$OS.type == "windows" && identical(Sys.getlocale("LC_CTYPE"), "C")) {
  suppressWarnings(Sys.setlocale("LC_CTYPE", "Chinese (Simplified)_China.936"))
}
BASE_DIR <- "D:/2026/AA综述数据挖掘/outputs/figure2_complete_20261102"
setwd(enc2native(BASE_DIR))
INPUT <- "manuscript_primary.xlsx"
OUT <- "results"
DENSITY_MIN_UNITS <- 3L
SHOW_RIDGES <- TRUE
WIDTH_MM <- 200
HEIGHT_MM <- 260
DPI <- 600
# 本版本对应当前正文：669比较、40篇文献、146单元、20结局、14合并模型。
# 输入版本变化时会停止；不要为绕过报错而直接删除版本保护。

# ==================== 数据与模型函数 ====================
# Shared data and model layer for the revised ridgeline and forest plots.
# The input is sheet 1 (primary analysis) of meta_analysis_final_workbook.xlsx.
# Other sheets are audit/archive records and must not enter the primary model.

plot_script_dir <- function() {
  arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(arg)) {
    return(dirname(normalizePath(sub("^--file=", "", arg[[1]]), winslash = "/")))
  }
  getwd()
}

plot_set_windows_locale <- function() {
  if (.Platform$OS.type == "windows") {
    # Some Windows R builds start in the C locale and cannot expand Chinese paths.
    current <- Sys.getlocale("LC_CTYPE")
    if (identical(current, "C")) {
      suppressWarnings(Sys.setlocale("LC_CTYPE", "Chinese (Simplified)_China.936"))
    }
  }
}

plot_require_packages <- function(packages) {
  missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    stop("Missing R packages: ", paste(missing, collapse = ", "),
         ". Install them before rerunning; this script does not install packages.")
  }
}

plot_load_primary <- function(input_file) {
  plot_set_windows_locale()
  plot_require_packages(c("readxl", "metafor", "dplyr"))
  if (!file.exists(input_file)) stop("Final workbook not found: ", input_file)
  x <- readxl::read_excel(input_file, sheet = 1L, .name_repair = "minimal")
  required <- c("comparison_id", "source_row", "publication_key", "response",
                "shellfish_group", "setting", "article_title", "authors",
                "publication_year_verified", "n_c", "mean_c", "sd_c",
                "n_t", "mean_t", "sd_t", "yi", "vi",
                "author_final_SD_confirmation")
  absent <- setdiff(required, names(x))
  if (length(absent)) stop("Primary sheet is missing: ", paste(absent, collapse = ", "))
  if (nrow(x) != 669L) stop("Expected 669 author-adjudicated primary rows; found ", nrow(x))
  if (anyDuplicated(x$comparison_id)) stop("Duplicate comparison_id in primary sheet")
  if (length(unique(x$publication_key)) != 40L) stop("Expected 40 canonical primary publications")
  if (length(unique(x$response)) != 20L) stop("Expected 20 primary outcomes")
  numeric <- c("n_c", "mean_c", "sd_c", "n_t", "mean_t", "sd_t", "yi", "vi")
  if (!all(vapply(x[numeric], is.numeric, logical(1)))) {
    stop("Primary model columns must be numeric; check the workbook cell types")
  }
  if (any(!is.finite(as.matrix(x[numeric]))) ||
      any(x$n_c <= 1 | x$n_t <= 1 | x$sd_c <= 0 | x$sd_t <= 0 | x$vi <= 0)) {
    stop("Invalid n, SD, mean, yi or vi in the final primary input")
  }
  if (any(is.na(x$publication_key) | is.na(x$response) |
          is.na(x$shellfish_group) | is.na(x$setting))) {
    stop("Missing analytical-unit key field")
  }
  if (!all(as.character(x$author_final_SD_confirmation) %in% c("TRUE", "YES", "1"))) {
    stop("Final SD author confirmation is missing for one or more primary rows")
  }
  calc <- metafor::escalc(measure = "SMD", m1i = x$mean_t, sd1i = x$sd_t,
                          n1i = x$n_t, m2i = x$mean_c, sd2i = x$sd_c,
                          n2i = x$n_c, vtype = "LS", correct = TRUE)
  if (max(abs(x$yi - calc$yi)) > 1e-8 || max(abs(x$vi - calc$vi)) > 1e-7) {
    stop("Workbook yi/vi do not match recomputed Hedges' g and variance")
  }
  x
}

plot_aggregate_units <- function(x) {
  d <- x |>
    dplyr::group_by(publication_key, response, shellfish_group, setting) |>
    dplyr::summarise(
      n_comparisons = dplyr::n(),
      source_rows = paste(source_row, collapse = ";"),
      comparison_ids = paste(comparison_id, collapse = ";"),
      article_title = dplyr::first(article_title),
      authors = dplyr::first(authors),
      publication_year = dplyr::first(publication_year_verified),
      yi = sum(yi / vi) / sum(1 / vi),
      vi = 1 / sum(1 / vi),
      .groups = "drop"
    ) |>
    dplyr::arrange(response, publication_key, shellfish_group, setting)
  if (nrow(d) != 146L || sum(d$n_comparisons) != 669L) {
    stop("Aggregation differs from the adjudicated 146 units / 669 comparisons")
  }
  first_author <- vapply(strsplit(d$authors, ";", fixed = TRUE),
                         function(a) trimws(a[[1]]), character(1))
  d$Analytical_Unit_ID <- paste(d$publication_key, d$response,
                                d$shellfish_group, d$setting, sep = "::")
  d$Response_Variable <- d$response
  d$Publication_ID <- d$publication_key
  d$Bivalve_Group <- d$shellfish_group
  d$Study_Type <- d$setting
  d$Hedges_g <- d$yi
  d$SE <- sqrt(d$vi)
  d$CI_lower <- d$yi - 1.96 * d$SE
  d$CI_upper <- d$yi + 1.96 * d$SE
  d$Weight <- 1 / d$vi
  d$study_label <- paste0(first_author, " (", d$publication_year, ")")
  d
}

plot_fit_outcome <- function(d, minimum_k = 3L) {
  k <- nrow(d)
  n_pub <- length(unique(d$publication_key))
  if (k < minimum_k) {
    return(data.frame(k = k, n_pub = n_pub, Total_Effect = NA_real_,
                      CI_lower = NA_real_, CI_upper = NA_real_,
                      p_value = NA_real_, tau2 = NA_real_, I2 = NA_real_,
                      status = "descriptive"))
  }
  fit <- metafor::rma.uni(yi = d$yi, vi = d$vi, method = "SJ", test = "knha")
  data.frame(k = k, n_pub = n_pub, Total_Effect = as.numeric(fit$b),
             CI_lower = as.numeric(fit$ci.lb), CI_upper = as.numeric(fit$ci.ub),
             p_value = as.numeric(fit$pval), tau2 = as.numeric(fit$tau2),
             I2 = as.numeric(fit$I2), status = "OK")
}

plot_make_summary <- function(units, expected_summary_file = NULL) {
  summary <- units |>
    dplyr::group_by(Response_Variable) |>
    dplyr::group_modify(~ plot_fit_outcome(.x)) |>
    dplyr::ungroup() |>
    dplyr::arrange(Response_Variable)
  summary$p_fdr <- NA_real_
  pooled <- which(is.finite(summary$p_value))
  summary$p_fdr[pooled] <- stats::p.adjust(summary$p_value[pooled], method = "BH")
  summary$result_label <- ifelse(
    summary$status == "OK",
    paste0("k = ", summary$k, "; n_pub = ", summary$n_pub,
           "; g = ", sprintf("%.2f", summary$Total_Effect),
           "; P_FDR ", ifelse(summary$p_fdr < 0.001,
                              "< 0.001", paste0("= ", sprintf("%.3f", summary$p_fdr)))),
    paste0("k = ", summary$k, "; n_pub = ", summary$n_pub,
           "; descriptive only")
  )
  if (nrow(summary) != 20L || sum(summary$status == "OK") != 14L) {
    stop("Expected 20 outcomes, of which 14 are pooled")
  }
  if (!is.null(expected_summary_file) && file.exists(expected_summary_file)) {
    expected <- utils::read.csv(expected_summary_file, stringsAsFactors = FALSE)
    m <- merge(summary, expected, by.x = "Response_Variable", by.y = "response")
    if (nrow(m) != 20L || any(m$k.x != m$k.y) ||
        max(abs(m$Total_Effect - m$g), na.rm = TRUE) > 1e-6 ||
        max(abs(m$p_fdr.x - m$p_fdr.y), na.rm = TRUE) > 1e-6) {
      stop("Recomputed model summary differs from the archived final analysis")
    }
  }
  summary
}

plot_prepare_data <- function(input_file, expected_summary_file = NULL) {
  x <- plot_load_primary(input_file)
  units <- plot_aggregate_units(x)
  summary <- plot_make_summary(units, expected_summary_file)
  list(comparisons = x, units = units, summary = summary)
}

# ==================== 内置布局测量函数 ====================
# Render-time panel-alignment helper for R patchwork figures.
#
# Source this file from the selected R plotting script. It measures patchwork's
# final panel cells on a device with the same physical dimensions as the export,
# writes the backend-neutral JSON manifest consumed by audit_panel_alignment.py,
# and can run the blocking audit in one call.

.nature_alignment_groups <- function(groups) {
  if (is.null(groups)) {
    return(NULL)
  }
  lapply(groups, function(group) as.character(unlist(group, use.names = FALSE)))
}

.nature_alignment_panel_rows <- function(grob) {
  rows <- grob$layout[grepl("^panel(?:-[0-9]+)?$", grob$layout$name, perl = TRUE), , drop = FALSE]
  if (nrow(rows) < 2) {
    stop("At least two patchwork panel cells are required for alignment QA", call. = FALSE)
  }
  rows[order(rows$t, rows$l), , drop = FALSE]
}

write_patchwork_panel_layout <- function(
  plot,
  manifest_path,
  width_in,
  height_in,
  panel_ids = NULL,
  row_groups = NULL,
  column_groups = NULL,
  exemptions = list()
) {
  for (package in c("patchwork", "grid", "jsonlite")) {
    if (!requireNamespace(package, quietly = TRUE)) {
      stop(sprintf("Package '%s' is required for patchwork alignment QA", package), call. = FALSE)
    }
  }
  if (!is.numeric(width_in) || length(width_in) != 1 || !is.finite(width_in) || width_in <= 0 ||
      !is.numeric(height_in) || length(height_in) != 1 || !is.finite(height_in) || height_in <= 0) {
    stop("width_in and height_in must be positive finite numbers", call. = FALSE)
  }

  probe_path <- tempfile(fileext = ".pdf")
  grDevices::cairo_pdf(probe_path, width = width_in, height = height_in, family = "Arial")
  device_open <- TRUE
  on.exit({
    if (device_open) grDevices::dev.off()
    unlink(probe_path)
  }, add = TRUE)
  grob <- patchwork::patchworkGrob(plot)
  panel_rows <- .nature_alignment_panel_rows(grob)
  if (is.null(panel_ids)) {
    panel_ids <- vapply(
      seq_len(nrow(panel_rows)),
      function(index) if (index <= length(letters)) letters[index] else paste0("panel-", index),
      character(1)
    )
  }
  panel_ids <- as.character(panel_ids)
  if (length(panel_ids) != nrow(panel_rows) || anyDuplicated(panel_ids) || any(!nzchar(panel_ids))) {
    stop("panel_ids must be unique, non-empty, and match the measured patchwork panels", call. = FALSE)
  }

  grid::grid.newpage()
  grid::grid.draw(grob)
  grid::grid.force()

  # Resolve null units in the same device-sized grid layout used by gtable.
  grid::pushViewport(grid::viewport(layout = grid::grid.layout(
    nrow = length(grob$heights), ncol = length(grob$widths),
    widths = grob$widths, heights = grob$heights, respect = grob$respect)))
  panels <- lapply(seq_len(nrow(panel_rows)), function(index) {
    row <- panel_rows[index, ]
    grid::pushViewport(grid::viewport(layout.pos.row = c(row$t,row$b), layout.pos.col = c(row$l,row$r)))
    lower <- grid::deviceLoc(grid::unit(0,"npc"),grid::unit(0,"npc"),valueOnly=TRUE)
    upper <- grid::deviceLoc(grid::unit(1,"npc"),grid::unit(1,"npc"),valueOnly=TRUE)
    grid::popViewport()
    left <- lower$x * 72
    bottom <- lower$y * 72
    right <- upper$x * 72
    top <- upper$y * 72
    list(
      id = panel_ids[index],
      bbox_pt = unname(c(left, bottom, right, top)),
      grid_id = "patchwork-grid-1",
      row_start = as.integer(row$t - 1),
      row_stop = as.integer(row$b),
      col_start = as.integer(row$l - 1),
      col_stop = as.integer(row$r)
    )
  })
  grid::popViewport()

  manifest <- list(
    schema_version = 1L,
    backend = "r-patchwork",
    figure = list(width_pt = width_in * 72, height_pt = height_in * 72),
    panels = panels,
    exemptions = exemptions
  )
  normalized_rows <- .nature_alignment_groups(row_groups)
  normalized_columns <- .nature_alignment_groups(column_groups)
  if (!is.null(normalized_rows)) {
    manifest$row_groups <- normalized_rows
  }
  if (!is.null(normalized_columns)) {
    manifest$column_groups <- normalized_columns
  }

  dir.create(dirname(manifest_path), recursive = TRUE, showWarnings = FALSE)
  temporary_path <- tempfile(pattern = ".panel-layout-", tmpdir = dirname(manifest_path), fileext = ".json")
  jsonlite::write_json(manifest, temporary_path, auto_unbox = TRUE, pretty = TRUE, digits = NA)
  if (!file.rename(temporary_path, manifest_path)) {
    unlink(temporary_path)
    stop("Could not activate the patchwork alignment manifest atomically", call. = FALSE)
  }

  grDevices::dev.off()
  device_open <- FALSE
  unlink(probe_path)
  invisible(manifest)
}


# 单文件内置R几何门槛：在最终设备上量取绘图区，并检查共用左右边界。
require_patchwork_panel_alignment <- function(
  plot, manifest_path, report_path, width_in, height_in,
  panel_ids, column_groups, tolerance_pt = 1.5
) {
  manifest <- write_patchwork_panel_layout(
    plot=plot, manifest_path=manifest_path, width_in=width_in,
    height_in=height_in, panel_ids=panel_ids, column_groups=column_groups
  )
  boxes <- do.call(rbind,lapply(manifest$panels,function(x) as.numeric(x$bbox_pt)))
  rownames(boxes) <- panel_ids
  stopifnot(all(is.finite(boxes)),all(boxes[,3]>boxes[,1]),all(boxes[,4]>boxes[,2]))
  checks <- lapply(column_groups,function(ids) {
    b <- boxes[ids,,drop=FALSE]
    data.frame(group=paste(ids,collapse="/"),
      left_spread_pt=diff(range(b[,1])),right_spread_pt=diff(range(b[,3])),
      width_spread_pt=diff(range(b[,3]-b[,1])))
  })
  checks <- do.call(rbind,checks)
  passed <- all(as.matrix(checks[,-1,drop=FALSE])<=tolerance_pt)
  jsonlite::write_json(list(verdict=if(passed) "PASS" else "FAIL",
    tolerance_pt=tolerance_pt,checks=checks),report_path,pretty=TRUE,auto_unbox=TRUE)
  if(!passed) stop("Panel geometry check failed; inspect ",report_path)
  message("R panel alignment: PASS (",tolerance_pt," pt tolerance)")
  invisible(manifest)
}

# ==================== 主分析与绘图 ====================
plot_require_packages(c("ggplot2","ggridges","patchwork","jsonlite","clubSandwich"))
library(ggplot2); library(patchwork)
dir.create(OUT,recursive=TRUE,showWarnings=FALSE)
z<-plot_prepare_data(INPUT)
d<-z$units; s<-z$summary
stopifnot(nrow(d)==146L,length(unique(d$Publication_ID))==40L)
# Publication-cluster sensitivity changes uncertainty, not the primary point estimate.
cr<-lapply(split(d,d$Response_Variable),function(x){
 if(nrow(x)<3) return(NULL)
 fit<-metafor::rma.uni(yi=x$yi,vi=x$vi,method="SJ",test="knha")
 ct<-clubSandwich::coef_test(fit,vcov="CR2",cluster=x$publication_key,test="Satterthwaite")
 data.frame(Response_Variable=x$Response_Variable[1],p_CR2=ct$p_Satt[1],df_CR2=ct$df_Satt[1])
})
cr<-do.call(rbind,cr); cr$p_CR2_FDR<-p.adjust(cr$p_CR2,"BH")
s<-merge(s,cr,by="Response_Variable",all.x=TRUE,sort=FALSE)
write.csv(d,file.path(OUT,"analytical_units.csv"),row.names=FALSE,fileEncoding="UTF-8")
write.csv(s,file.path(OUT,"outcome_summary.csv"),row.names=FALSE,fileEncoding="UTF-8")
write.csv(z$comparisons,file.path(OUT,"primary_comparisons.csv"),row.names=FALSE,fileEncoding="UTF-8")
cols_group<-c(Oyster="#3E78B2",Mussels="#4F9D69",Clam="#C69A28",Scallop="#8C6BB1")
shapes<-c(Aquaculture=16,Reef=17,Mesocosm=15)
labels <- c(
  NH4_flux =
    "plain(NH)[4]^'+'~plain(flux)",
  NH4_concentration =
    "plain(NH)[4]^'+'~plain(concentration)",
  
  PO4_flux =
    "plain('Reactive P flux')",
  PO4_concentration =
    "plain('Reactive P concentration')",
  
  NO3_flux =
    "plain(NO)[3]^'-'~plain(flux)",
  NO3_concentration =
    "plain(NO)[3]^'-'~plain(concentration)",
  
  NO2_flux =
    "plain(NO)[2]^'-'~plain(flux)",
  NO2_concentration =
    "plain(NO)[2]^'-'~plain(concentration)",
  
  NOx_flux =
    "plain(NO)[plain(x)]~plain(flux)",
  NOx_concentration =
    "plain(NO)[plain(x)]~plain(concentration)",
  
  N2_flux =
    "plain(Net)~plain(N)[2]~plain(exchange)",
  
  CH4_flux =
    "plain(CH)[4]~plain(flux)",
  CO2_flux =
    "plain(CO)[2]~plain(flux)",
  N2O_flux =
    "plain(N)[2]*plain(O)~plain(flux)",
  
  O2_flux =
    "plain(O)[2]~plain(flux)",
  O2_concentration =
    "plain(O)[2]~plain(concentration)",
  
  POC_content =
    "plain('POC content')",
  PON_content =
    "plain('PON content')",
  POC_concentration =
    "plain('POC concentration')",
  PON_concentration =
    "plain('PON concentration')"
)
orders<-list(A=c("NH4_flux","PO4_flux","NO3_flux","NO2_flux","NOx_flux","N2_flux",
 "NH4_concentration","NO3_concentration","NO2_concentration","NOx_concentration","PO4_concentration"),
 B=c("CO2_flux","CH4_flux","N2O_flux"),
 C=c("O2_flux","O2_concentration","POC_content","PON_content","POC_concentration","PON_concentration"))
stopifnot(setequal(unlist(orders),s$Response_Variable))
# Deterministic vertical displacement keeps each point and its CI at the same y.
offsets<-c(Oyster=-.09,Mussels=-.03,Clam=.03,Scallop=.09)
support<-d |> dplyr::group_by(Response_Variable,Bivalve_Group) |>
 dplyr::summarise(units=dplyr::n(),publications=dplyr::n_distinct(Publication_ID),
 unique_g=dplyr::n_distinct(Hedges_g),.groups="drop") |>
 dplyr::mutate(draw_density=SHOW_RIDGES & units>=DENSITY_MIN_UNITS & unique_g>=2)
write.csv(support,file.path(OUT,"density_support.csv"),row.names=FALSE)
make_panel<-function(id,title){
 ord<-orders[[id]]; x<-d[d$Response_Variable %in% ord,]; q<-s[s$Response_Variable %in% ord,]
 x$y<-length(ord)+1-match(x$Response_Variable,ord)
 x$yp<-x$y+offsets[as.character(x$Bivalve_Group)]
 q$y<-length(ord)+1-match(q$Response_Variable,ord)
 r<-merge(x,support[support$draw_density,c("Response_Variable","Bivalve_Group")],by=c("Response_Variable","Bivalve_Group"))
 q$ann<-ifelse(q$status=="OK",sprintf("%d / %d   g=%.2f   P%s",q$k,q$n_pub,q$Total_Effect,
 ifelse(q$p_fdr<.001,"<0.001",paste0("=",sprintf("%.3f",q$p_fdr)))),
 sprintf("%d / %d   descriptive only",q$k,q$n_pub))
 p<-ggplot(x,aes(x=Hedges_g,y=y))+
 geom_vline(xintercept=0,linetype="dashed",colour="#777777",linewidth=.3)
 if(nrow(r)) p<-p+ggridges::geom_density_ridges(data=r,
 aes(fill=Bivalve_Group,group=interaction(Response_Variable,Bivalve_Group)),
 alpha=.20,colour=NA,scale=.55,rel_min_height=.015,show.legend=FALSE)
 p<-p+geom_segment(aes(x=CI_lower,xend=CI_upper,y=yp,yend=yp,colour=Bivalve_Group),
 linewidth=.28,alpha=.60)+
 geom_point(aes(y=yp,colour=Bivalve_Group,shape=Study_Type,size=Weight),alpha=.9,stroke=.25)+
 geom_segment(data=q[q$status=="OK",],aes(x=CI_lower,xend=CI_upper,y=y,yend=y),
 inherit.aes=FALSE,linewidth=.7,colour="black")+
 geom_point(data=q[q$status=="OK",],aes(x=Total_Effect,y=y),inherit.aes=FALSE,
 shape=23,fill="white",colour="black",size=2.1,stroke=.55)+
 geom_text(data=q,aes(x=Inf,y=y,label=ann),inherit.aes=FALSE,hjust=-.055,
 size=2.35,colour="#303030")+
   scale_y_continuous(
     breaks = seq_along(ord),
     labels = parse(text = unname(labels[rev(ord)])),
     limits = c(.5, length(ord) + .8),
     expand = expansion(mult = 0)
   ) +
 scale_x_continuous(expand=expansion(mult=c(.04,.04)))+
 scale_colour_manual("Bivalve group",values=cols_group,drop=FALSE)+
 scale_fill_manual(values=cols_group,guide="none")+
 scale_shape_manual("Study setting",values=shapes,drop=FALSE)+
 scale_size_continuous(range=c(.8,2),guide="none")+
 coord_cartesian(clip="off")+
 labs(title=paste0(id,"   ",title),subtitle="Analytical-unit effects and primary pooled estimates",
 x="Hedges' g (95% CI)",y=NULL)+
 guides(colour=guide_legend(order=1,override.aes=list(size=2,alpha=1)),
 shape=guide_legend(order=2,override.aes=list(size=2,alpha=1)))+
 theme_classic(base_size=8,base_family="sans")+
 theme(axis.line.y=element_blank(),axis.ticks.y=element_blank(),
 axis.text=element_text(size=7,colour="black"),axis.text.y=element_text(size=8,margin=margin(r=5)),
 axis.title.x=element_text(size=7.5),plot.title=element_text(size=9,face="bold"),
 plot.subtitle=element_text(size=6.5,colour="#555555"),
 plot.margin=margin(5,122,5,3),legend.position="bottom",legend.box="vertical",
 legend.title=element_text(size=7),legend.text=element_text(size=7),
 legend.key.width=grid::unit(9,"pt"),legend.key.height=grid::unit(9,"pt"))
 p
}
pA<-make_panel("A","Nutrients and nitrogen exchange")
pB<-make_panel("B","Greenhouse gases")
pC<-make_panel("C","Particulate matter and oxygen")
pB<-pB+guides(colour="none",shape="none")
pC<-pC+guides(colour="none",shape="none")
# Audit restored B-panel support directly from this run's aggregated primary data.
b_support<-support[support$Response_Variable %in% orders$B,]
write.csv(b_support,file.path(OUT,"B_panel_support_recheck.csv"),row.names=FALSE)
stopifnot(sum(b_support$draw_density)==3L,
 all(b_support$Bivalve_Group[b_support$draw_density]=="Oyster"))
co<-s[s$Response_Variable=="CO2_flux",]
foot<-sprintf("Annotations: k / publications; P = BH-adjusted P across 14 primary outcomes.\nCO2: primary P=%.3f; publication-cluster CR2 P=%.3f. Panels have different x scales.\nRidges: >=3 units per outcome/group; descriptive only; sparse densities are bandwidth-sensitive.",co$p_fdr,co$p_CR2_FDR)
p<-(pA/pB/pC)+plot_layout(heights=c(11.3,3.8,6.7),guides="collect")+
 plot_annotation(caption=foot,theme=theme(plot.caption=element_text(size=6.5,hjust=0),
 plot.margin=margin(3,3,3,3))) & theme(legend.position="bottom",legend.box="vertical")
require_patchwork_panel_alignment(p,file.path(OUT,"alignment_layout.json"),
 file.path(OUT,"alignment_audit.json"),width_in=WIDTH_MM/25.4,height_in=HEIGHT_MM/25.4,
 panel_ids=c("A","B","C"),column_groups=list(c("A","B","C")))
stem<-file.path(OUT,"Figure2_complete_ridgeline")
ggsave(paste0(stem,".pdf"),p,width=WIDTH_MM,height=HEIGHT_MM,units="mm",device=cairo_pdf,bg="white")
ggsave(paste0(stem,".png"),p,width=WIDTH_MM,height=HEIGHT_MM,units="mm",dpi=DPI,device=grDevices::png,type="cairo",bg="white")
ggsave(paste0(stem,".tiff"),p,width=WIDTH_MM,height=HEIGHT_MM,units="mm",dpi=DPI,device=grDevices::tiff,type="cairo",compression="lzw",bg="white")
# Separate B-panel view for visual checking (same primary data and density rule).
pB_review<-make_panel("B","Greenhouse gases")+
 labs(subtitle="Descriptive ridges: >=3 units per gas and bivalve group")
for(ext in c("pdf","png","tiff")) {
 filename<-file.path(OUT,paste0("Panel_B_complete.",ext))
 if(ext=="pdf") ggsave(filename,pB_review,width=WIDTH_MM,height=85,units="mm",device=cairo_pdf,bg="white")
 if(ext=="png") ggsave(filename,pB_review,width=WIDTH_MM,height=85,units="mm",dpi=DPI,device=grDevices::png,type="cairo",bg="white")
 if(ext=="tiff") ggsave(filename,pB_review,width=WIDTH_MM,height=85,units="mm",dpi=DPI,device=grDevices::tiff,type="cairo",compression="lzw",bg="white")
}
capture.output(sessionInfo(),file=file.path(OUT,"sessionInfo.txt"))
writeLines(c(paste("MD5 input:",tools::md5sum(INPUT)),
 "669 comparisons; 40 canonical publications; 146 units; 20 outcomes; 14 pooled.",
 "All analytical units and their CIs retained; no clipping of data range or outlier filtering.",
 "Densities are unweighted descriptive KDEs, not pooled evidence or group tests.",
 "Within-unit sampling covariance is not reconstructed."),file.path(OUT,"analysis_checks.txt"))
message("Completed Figure 2. NH4 = ",s$Total_Effect[s$Response_Variable=="NH4_flux"])

