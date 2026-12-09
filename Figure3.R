# Figure 3: sensitivity of bivalve-associated outcome-specific effect estimates.
# 在RStudio中打开本文件，全选运行；直接读取原始Excel，不依赖图2结果。
# 仅输入映射沿用图2，统计模型为各指标分别拟合，异质性不跨指标共用。
# 原表SD暂按SD、n按独立两组样本量解释；来源资格/误差类型/方向仍须原文审定。
# （Viechtbauer.，2010）；（Pustejovsky & Tipton.，2018）。完整文献见输出说明。
try(Sys.setlocale("LC_CTYPE", "Chinese (Simplified)_China.utf8"), silent=TRUE)
options(stringsAsFactors=FALSE)
INPUT_FILE <- "D:/2026/AA综述数据挖掘/New-Stata extraction-20261027.xlsx"
SHEET <- "Merge"
# 沿用当前图2的11指标；设NULL时分析原表全部已映射指标，不按显著性选择。
ENDPOINTS <- c("NH4_flux", "NH4_concentration", "PO4_flux", "N2_flux_method_unverified",
               "NO3_flux", "NO2_flux", "NOx_flux", "O2_flux", "CH4_flux", "N2O_flux", "CO2_flux")
EXTREME_CUTOFF <- 5 # 仅探索性压力测试，非来源资格判据；不删除主模型记录。
RHO_VALUES <- c(0.3, 0.6) # 出版物内等相关工作假设，并非真实共享对照相关系数。
DPI <- 300
WIDTH_IN <- 23
HEIGHT_IN <- 11
OUTPUT_DIR <- "D:/2026/AA综述数据挖掘/outputs/figure3_R_20261029/results"
RUN_LOO <- TRUE
PALETTE <- c(coral="#F27468", pink="#F8C9C2", teal="#85B5B3",
             yellow="#F4D26C", blue="#457B9D", orange="#F3AA63")
# 效应方向：蓝=正，珊瑚=负；其他颜色用作组标题/基准/留一研究点。
pkgs <- c("readxl","stringi","dplyr","tidyr","metafor","clubSandwich",
          "ggplot2","patchwork","ragg","jsonlite")
missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly=TRUE)]
if(length(missing)) stop("请先运行 install.packages(c(",
  paste(sprintf('"%s"',missing),collapse=","), "))")
suppressPackageStartupMessages({library(dplyr); library(tidyr); library(ggplot2); library(patchwork)})
dir.create(OUTPUT_DIR, recursive=TRUE, showWarnings=FALSE)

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
  "N2_flux_method_unverified" = "N₂-labelled flux (method unverified)",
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
if (any(!nzchar(title_key) | is.na(title_key))) stop("Study标题缺失，无法构建出版物聚类。")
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


# -------- 原始数据审计与模型函数 --------
if(is.null(ENDPOINTS)) ENDPOINTS <- unique(dat$endpoint)
if(any(!ENDPOINTS %in% dat$endpoint)) stop("ENDPOINTS包含原表没有的指标。")
input <- dat[dat$numeric_ok & dat$endpoint %in% ENDPOINTS & is.finite(dat$vi) & dat$vi>0 & is.finite(dat$yi),]
write_csv(input,"03_model_input.csv")
write_csv(unique(dat[,c("publication_cluster","publication_id_original","article_title")]),"04_publication_keys.csv")
stopifnot(!anyDuplicated(input$comparison_id))
warnings_log <- character()
fit_working <- function(d,rho=0,common_variance=FALSE) {
  if(nrow(d)<3 || length(unique(d$publication_cluster))<2) stop("少于3条比较或2篇出版物，不拟合。")
  vv <- d$vi
  if(common_variance) vv[] <- median(vv)
  V <- diag(vv)
  if(rho>0) for(ids in split(seq_len(nrow(d)), d$publication_cluster)) {
    V[ids,ids] <- rho*sqrt(outer(vv[ids],vv[ids]))
    diag(V)[ids] <- vv[ids]
  }
  withCallingHandlers(metafor::rma.mv(yi,V=V,
    random=~1|publication_cluster/comparison_id,data=d,method="REML",test="z",sparse=TRUE),
    warning=function(w) { warnings_log <<- c(warnings_log,conditionMessage(w)); invokeRestart("muffleWarning") })
}
make_result <- function(d,ep,spec,rho=0,common_variance=FALSE,fit=NULL,cr2=FALSE) {
  out <- data.frame(endpoint=ep,spec=spec,estimate=NA_real_,se=NA_real_,lower=NA_real_,upper=NA_real_,
    df=NA_real_,m=nrow(d),J=length(unique(d$publication_cluster)),rho=rho,
    interval=if(cr2) "CR2 t interval" else "Model normal interval",status="not estimable")
  tryCatch({
    if(is.null(fit)) fit <- fit_working(d,rho,common_variance)
    out$estimate <- as.numeric(coef(fit)[1])
    out$se <- sqrt(vcov(fit)[1,1]); critical <- qnorm(.975)
    if(cr2) {
      robustV <- clubSandwich::vcovCR(fit,cluster=d$publication_cluster,type="CR2")
      ct <- clubSandwich::coef_test(fit,vcov=robustV,test="Satterthwaite")
      out$df <- as.numeric(ct$df_Satt[1]); out$se <- sqrt(robustV[1,1])
      if(!is.finite(out$df) || out$df<=0 || !is.finite(out$se) || out$se<=0) stop("CR2 df/SE无效")
      critical <- qt(.975,out$df)
    }
    out$lower <- out$estimate-critical*out$se
    out$upper <- out$estimate+critical*out$se
    if(any(!is.finite(c(out$lower,out$upper)))) stop("区间无界")
    out$status <- if(out$J<=3 || (cr2 && out$df<4)) "exploratory: few clusters or low df" else "estimated"
    out
  },error=function(e) {out$lower<-out$upper<-NA_real_;out$status<-paste("not estimable:",conditionMessage(e));out})
}

res <- list(); loo <- list(); models <- list()
for(ep in ENDPOINTS) {
  d <- input[input$endpoint==ep,]
  message("Figure3: ",ep,"; m=",nrow(d),"; J=",length(unique(d$publication_cluster)))
  basefit <- tryCatch(fit_working(d),error=function(e) NULL)
  models[[ep]] <- basefit
  res[[length(res)+1L]] <- make_result(d,ep,"Primary",fit=basefit)
  res[[length(res)+1L]] <- make_result(d,ep,"CR2",fit=basefit,cr2=TRUE)
  for(rho in RHO_VALUES) res[[length(res)+1L]] <- make_result(d,ep,paste0("rho=",rho),rho=rho)
  res[[length(res)+1L]] <- make_result(d,ep,"Common variance",common_variance=TRUE)
  trimmed <- d[abs(d$yi)<EXTREME_CUTOFF,]
  res[[length(res)+1L]] <- make_result(trimmed,ep,"Extreme-value restriction")
  if(RUN_LOO) for(pub in unique(d$publication_cluster)) {
    remaining <- d[d$publication_cluster!=pub,]
    row <- make_result(remaining,ep,"Leave one publication out")
    row$omitted_publication <- pub
    row$omitted_title <- d$article_title[match(pub,d$publication_cluster)]
    row$removed_records <- sum(d$publication_cluster==pub)
    loo[[length(loo)+1L]] <- row
  }
}
results <- bind_rows(res)
loo_results <- bind_rows(loo)
write_csv(results,"05_specification_results.csv")
write_csv(loo_results,"06_leave_one_publication_out.csv")
saveRDS(models,file.path(OUTPUT_DIR,"primary_models.rds"))
writeLines(unique(warnings_log),file.path(OUTPUT_DIR,"model_warnings.txt"))
primary <- results[results$spec=="Primary",]
cr2_rows <- results[results$spec=="CR2",]
ok <- is.finite(primary$estimate)&is.finite(cr2_rows$estimate)
stopifnot(all(abs(primary$estimate[ok]-cr2_rows$estimate[ok])<1e-10))

# C的横线是留一出版物点估计的最小-最大范围，不是95%CI。
if(nrow(loo_results)) {
  loo_summary <- loo_results %>% group_by(endpoint) %>% summarise(
    n_attempted=n(),n_success=sum(is.finite(lower)&is.finite(upper)),
    min_estimate=if(any(is.finite(lower)&is.finite(upper))) min(estimate[is.finite(lower)&is.finite(upper)]) else NA_real_,
    max_estimate=if(any(is.finite(lower)&is.finite(upper))) max(estimate[is.finite(lower)&is.finite(upper)]) else NA_real_,.groups="drop") %>%
    left_join(primary %>% select(endpoint,full_estimate=estimate),by="endpoint") %>%
    mutate(max_abs_change=pmax(abs(min_estimate-full_estimate),abs(max_estimate-full_estimate)),
           sign_changes=ifelse(is.finite(full_estimate),min_estimate*full_estimate<0|max_estimate*full_estimate<0,NA))
} else loo_summary <- data.frame()
write_csv(loo_summary,"07_LOO_summary.csv")
saveRDS(list(dat=dat,input=input,results=results,loo_results=loo_results,
  loo_summary=loo_summary,primary=primary,endpoint_labels=endpoint_labels),
  file.path(OUTPUT_DIR,"render_data.rds"))

# -------- 图形契约：A依赖假设；B权重和极端值；C来源影响 --------
# A/B均为同一指标合并g；不是淡水-海水或贝类类群对比。
# 保留11指标，按同一顺序横向排列；所有未选择的原表记录仍归档在01表。
# 标记大小不表示来源数。未估计的区间显示n.e.，不截断极宽区间。
# 统一指标显示名称；\n表示换行
canonical_labels <- c(
  NH4_flux                  = "NH₄⁺ flux",
  NH4_concentration         = "NH₄⁺\nconcentration",
  PO4_flux                  = "PO₄³⁻ flux",
  N2_flux_method_unverified = "Net N₂ exchange",
  NO3_flux                  = "NO₃⁻ flux",
  NO2_flux                  = "NO₂⁻ flux",
  NOx_flux                  = "NOₓ flux",
  O2_flux                   = "O₂ flux",
  CH4_flux                  = "CH₄ flux",
  N2O_flux                  = "N₂O flux",
  CO2_flux                  = "CO₂ flux"
)

# 按当前指标顺序应用名称；其他指标沿用原名称
display_labels <- endpoint_labels[ENDPOINTS]
matched <- ENDPOINTS %in% names(canonical_labels)
display_labels[matched] <- unname(
  canonical_labels[ENDPOINTS[matched]]
)
names(display_labels) <- ENDPOINTS
specA <- c("Primary","CR2",paste0("rho=",RHO_VALUES))
specB <- c("Primary","Common variance","Extreme-value restriction")
spec_labels <- c(
  Primary = "Exploratory baseline, model CI",
  CR2 = "Exploratory baseline, CR2 CI",
  setNames(
    paste0("Working ρ = ", RHO_VALUES),
    paste0("rho=", RHO_VALUES)
  ),
  "Common variance" = "Common sampling variance",
  "Extreme-value restriction" = paste0("Only |g| < ", EXTREME_CUTOFF)
)
plot_data <- results %>% mutate(endpoint=factor(endpoint,levels=ENDPOINTS),
  direction=ifelse(estimate>=0,"Positive","Negative"),
  valid=is.finite(lower)&is.finite(upper),
  symbol=ifelse(spec=="CR2","CR2","Model"))

# 使用A/B/C合并范围设定每个指标的统一线性横轴；禁止截断CR2区间。
ranges <- lapply(ENDPOINTS,function(ep) {
  z <- results[results$endpoint==ep,]
  v <- c(0,z$lower,z$upper,if(nrow(loo_results)) loo_results$estimate[loo_results$endpoint==ep])
  v <- v[is.finite(v)]
  rr <- if(length(v)>1) range(v) else c(-1,1)
  if(diff(rr)==0) rr <- rr+c(-1,1)
  pad <- .10*diff(rr)
  data.frame(endpoint=factor(ep,levels=ENDPOINTS),x=rr+c(-pad,pad),y=1)
}) %>% bind_rows()
theme_common <- theme_classic(base_size=10,base_family="Arial") + theme(
  axis.title.y=element_blank(),axis.line.y=element_blank(),axis.ticks.y=element_blank(),
  axis.text=element_text(color="#333333",size=9),axis.text.y=element_text(size=9.5),
  axis.title.x=element_text(size=10),strip.background=element_blank(),
  strip.text=element_text(size=10,face="bold",margin=margin(b=8)),
  panel.spacing.x=unit(8,"pt"),plot.title=element_text(size=13,face="bold",color=PALETTE["blue"]),
  plot.subtitle=element_text(size=9,color="#444444"),
  plot.margin=margin(8,10,8,8),legend.position="bottom",legend.text=element_text(size=9))

spec_plot <- function(specs,title,subtitle,show_strips=TRUE) {
  pp <- plot_data %>% filter(spec %in% specs) %>% mutate(y=length(specs)+1-match(spec,specs))
  p <- ggplot(pp,aes(x=estimate,y=y)) +
    geom_blank(data=ranges,aes(x=x,y=y),inherit.aes=FALSE) +
    geom_vline(xintercept=0,linetype="dashed",linewidth=.35,color="#777777") +
    geom_segment(data=filter(pp,valid),aes(x=lower,xend=upper,yend=y,color=direction),linewidth=.65) +
    geom_point(data=filter(pp,valid),aes(color=direction,shape=symbol),size=4.5,stroke=1.0,fill="white") +
    geom_text(data=filter(pp,!valid),aes(x=0,label="n.e."),color="#777777",size=3.0) +
    facet_wrap(~endpoint,nrow=1,scales="free_x",drop=FALSE,labeller=as_labeller(display_labels)) +
    scale_y_continuous(breaks=rev(seq_along(specs)),labels=unname(spec_labels[specs]),
                       limits=c(.45,length(specs)+.8),expand=c(0,0)) +
    scale_x_continuous(n.breaks=3) +
    scale_color_manual(values=c(Positive=unname(PALETTE["blue"]),Negative=unname(PALETTE["coral"])),
                       name=NULL,labels=c(Negative="Negative g",Positive="Positive g")) +
    scale_shape_manual(values=c(Model=16,CR2=21),limits=c("Model","CR2"),drop=FALSE,
                       name=NULL,labels=c(Model="Model CI",CR2="CR2 CI")) +
    labs(title=title,subtitle=subtitle,x="Pooled Hedges' g (95% CI)") + theme_common
  if(!show_strips) p <- p+theme(strip.text=element_blank())
  p
}
pA <- spec_plot(specA,"A  Sensitivity to dependence and inference",
  "Each outcome fitted separately; ρ is a working within-publication sampling-error correlation.")
pB <- spec_plot(specB,"B  Sensitivity to weighting and extreme effects",
  "Common variance assigns median sampling variance to every record; |g| restriction is exploratory.",FALSE) +
  guides(color="none",shape="none")

if(nrow(loo_results)) {
  lc <- loo_results %>% filter(is.finite(lower),is.finite(upper)) %>% group_by(endpoint) %>%
    arrange(omitted_publication,.by_group=TRUE) %>% mutate(y=if(n()==1) 1 else seq(.68,1.32,length.out=n())) %>% ungroup() %>%
    mutate(endpoint=factor(endpoint,levels=ENDPOINTS))
  ls <- loo_summary %>% mutate(endpoint=factor(endpoint,levels=ENDPOINTS))
  base <- primary %>% mutate(endpoint=factor(endpoint,levels=ENDPOINTS))
  pC <- ggplot() + geom_blank(data=ranges,aes(x=x,y=y)) +
    geom_vline(xintercept=0,linetype="dashed",linewidth=.35,color="#777777") +
    geom_segment(data=ls,aes(x=min_estimate,xend=max_estimate,y=1,yend=1),color=PALETTE["orange"],linewidth=1) +
    geom_point(data=lc,aes(x=estimate,y=y),color=PALETTE["teal"],size=3,alpha=.7) +
    geom_point(data=base,aes(x=estimate,y=1),shape=23,fill=PALETTE["yellow"],color="#555555",size=5) +
    facet_wrap(~endpoint,nrow=1,scales="free_x",drop=FALSE,labeller=as_labeller(display_labels)) +
    scale_y_continuous(breaks=1,labels="Leave one publication out",limits=c(.45,1.7),expand=c(0,0)) +
    scale_x_continuous(n.breaks=3) + labs(title="C  Sensitivity to individual publications",
      subtitle="Teal dots: leave-one-publication-out estimates; orange line: their range (not a CI); yellow diamond: full-data estimate.",
      x="Pooled Hedges' g after omitting one publication") +theme_common+theme(strip.text=element_blank())
} else stop("RUN_LOO=FALSE不能生成完整ABC；请设TRUE。")
figure <- (pA / pB / pC) +
  plot_layout(
    heights = c(4.6, 4, 2.9),
    guides = "collect"
  ) &
  theme(
    legend.position = "bottom",
    plot.title      = element_text(color = "black", size = 18, face = "bold"),
    plot.subtitle   = element_text(color = "black", size = 13),
    strip.text      = element_text(color = "black", size = 14, face = "bold"),
    axis.title.x    = element_text(color = "black", size = 14),
    axis.text.x     = element_text(color = "black", size = 12),
    axis.text.y     = element_text(color = "black", size = 13),
    legend.title   = element_text(color = "black", size = 14),
    legend.text    = element_text(color = "black", size = 13)
  )

# -------- 保存与几何核查 --------
cmd <- grep("^--file=",commandArgs(FALSE),value=TRUE)
script_dir <- if(length(cmd)) dirname(normalizePath(sub("^--file=","",cmd[1]),winslash="/")) else dirname(OUTPUT_DIR)
helper <- file.path(script_dir,"facet_panel_alignment.R")
auditor <- file.path(script_dir,"audit_panel_alignment.py")
if(file.exists(helper)&&file.exists(auditor)&&nzchar(Sys.which("python"))) {
  source(helper,encoding="UTF-8")
  n <- length(ENDPOINTS)
  ids <- paste0(rep(c("A","B","C"),each=n),seq_len(n))
  require_patchwork_panel_alignment(figure,
    manifest_path=file.path(OUTPUT_DIR,"panel_layout.json"),
    report_path=file.path(OUTPUT_DIR,"panel_alignment.json"),width_in=WIDTH_IN,height_in=HEIGHT_IN,
    panel_ids=ids,row_groups=split(ids,rep(c("A","B","C"),each=n)),
    column_groups=lapply(seq_len(n),function(i) ids[c(i,n+i,2*n+i)]),
    audit_script=auditor,python=Sys.which("python"),strict=TRUE)
} else warning("未执行自动对齐核查：辅助脚本或Python不可用；仍可绘图。")
# 隐藏A、B、C标题下面的三行说明文字
figure <- figure & theme(
  plot.subtitle = element_blank()
)

stem <- file.path(OUTPUT_DIR, "Figure3_ABC")
ggsave(paste0(stem,".pdf"),figure,device=grDevices::cairo_pdf,width=WIDTH_IN,height=HEIGHT_IN,units="in",bg="white",limitsize=FALSE)
ggsave(paste0(stem,".png"),figure,device=ragg::agg_png,width=WIDTH_IN,height=HEIGHT_IN,units="in",dpi=DPI,bg="white",limitsize=FALSE)
ggsave(paste0(stem,".tiff"),figure,device=ragg::agg_tiff,width=WIDTH_IN,height=HEIGHT_IN,units="in",dpi=DPI,compression="lzw",bg="white",limitsize=FALSE)
notes <- c(
  sprintf("原表%d条；数值有效%d条；11指标模型输入%d条（指标数量由ENDPOINTS控制）。",nrow(dat),sum(dat$numeric_ok),nrow(input)),
  "直接读取原始Excel；主模型不按g大小筛选；未选指标仍保留在01表。所有新增方案均为探索性。",
  "各指标分别拟合REML出版物+比较两层随机截距，不与图2共用跨指标异质性参数；因此基准估计可与图2不同。",
  "g = 处理组减对照组的标准化均差。正值不代表生态改善；通量界面、正负方向、来源资格仍待原文审定。",
  "标题标准化后作为出版物键；同题名归并不等于核实了独立研究，也不能识别跨论文复用数据。",
  "工作V默认对角；rho=0.3/0.6在同出版物同指标内设等相关，仅是假设范围；随机效应不能恢复真实抽样协方差。",
  "CR2与常规区间使用同一拟合点估计；CR2使用Satterthwaite自由度；低df与小J在结果表标记。",
  "共同方差方案令所有抽样方差等于该指标原始vi中位数；属共同精度压力测试，不声称识别真实抽样方差。",
  "|g|<5仅压力测试，须回查极端值原因；真实数据纠错不能作为任意可选方案。",
  "C横线为成功拟合的留一出版物点估计最小-最大范围，不是置信区间。所有失败拟合保留在表06。",
  "不使用lnRR：多个通量存在非正均值，不取绝对值、不加常数强制转换。",
  "未拟合实验序列聚合、温度调整、盐度调整：原表尚无已核实的独立实验及相应标准字段。",
  "各列横轴范围可不同，但同一列ABC一致；极宽区间保留，避免隐去低自由度不确定性。",
  "只输出PNG/TIFF/PDF三种图片格式。配色按用户色号：#F27468 #F8C9C2 #85B5B3 #F4D26C #457B9D #F3AA63。",
  "方法引用：（Viechtbauer.，2010）；（Pustejovsky & Tipton.，2018）。",
  "Viechtbauer, W., (2010). Conducting meta-analyses in R with the metafor package. Journal of Statistical Software, 36(3), 1–48. https://doi.org/10.18637/jss.v036.i03",
  "Pustejovsky, J. E., Tipton, E., (2018). Small-sample methods for cluster-robust variance estimation and hypothesis testing in fixed effects models. Journal of Business & Economic Statistics, 36(4), 672–683. https://doi.org/10.1080/07350015.2016.1247004"
)
writeLines(enc2utf8(notes),file.path(OUTPUT_DIR,"使用与统计说明.txt"),useBytes=TRUE)
capture.output(sessionInfo(),file=file.path(OUTPUT_DIR,"sessionInfo.txt"))
message("完成：",stem,".png / .tiff / .pdf")
if(interactive()) print(figure)
