# S3: categorical moderator inference and evidence coverage (NOT exposure gradients).
# Open as UTF-8 in RStudio, then Source. Original workbook is read only.
# Methods: (Viechtbauer., 2010); (Pustejovsky & Tipton., 2018).
try(Sys.setlocale("LC_CTYPE", "Chinese (Simplified)_China.utf8"), silent=TRUE)
options(stringsAsFactors=FALSE)
INPUT_FILE <- "D:/2026/AA综述数据挖掘/New-Stata extraction-20261027.xlsx"
OUT <- "D:/2026/AA综述数据挖掘/outputs/figureS3_R_20261029/results"
SCRIPT_DIR <- dirname(OUTPUT_DIR)
SHEET <- "Merge"
ENDPOINTS <- c("NH4_flux", "NH4_concentration", "PO4_flux", "N2_flux_method_unverified",
               "NO3_flux", "NO2_flux", "NOx_flux", "O2_flux", "CH4_flux", "N2O_flux", "CO2_flux")
WIDTH_MM <- 245; HEIGHT_MM <- 115; DPI <- 600
RUN_RHO_SENSITIVITY <- TRUE
RHO_VALUES <- c(0, .3, .6) # working correlations, NOT measured shared-control correlations
pkgs <- c("readxl","stringi","dplyr","tidyr","metafor","clubSandwich","ggplot2","patchwork","ragg","jsonlite")
missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly=TRUE)]
if(length(missing)) stop("Install missing packages: install.packages(c(",paste(sprintf('"%s"',missing),collapse=","),"))")
suppressPackageStartupMessages({library(dplyr); library(tidyr); library(ggplot2); library(patchwork)})
dir.create(OUTPUT_DIR, recursive=TRUE, showWarnings=FALSE)
write_csv <- function(x,name) {
  con <- file(file.path(OUTPUT_DIR,name),"w",encoding="UTF-8"); on.exit(close(con))
  cat("\ufeff",file=con); write.table(x,con,sep=",",row.names=FALSE,na="",qmethod="double")
}
numeric_clean <- function(x) {
  s <- stringi::stri_trans_nfkc(trimws(as.character(x)))
  s <- gsub("\u2212","-",s,fixed=TRUE)
  th <- grepl("^[+-]?[0-9]{1,3}(,[0-9]{3})+(\\.[0-9]+)?$",s)
  s[th] <- gsub(",","",s[th],fixed=TRUE)
  suppressWarnings(as.numeric(s))
}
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
raw <- as.data.frame(readxl::read_excel(INPUT_FILE,sheet=SHEET,col_types="text"))
required <- c("Study","Shellfish group","Study type","Time group","Measurement index",
              "n.c","m.c","sd.c","n.e","m.e","sd.e","Publication ID")
if(length(setdiff(required,names(raw)))) stop("Missing columns: ",paste(setdiff(required,names(raw)),collapse=", "))
raw$source_excel_row <- seq_len(nrow(raw))+1L
key <- gsub("[^a-z0-9]","",tolower(stringi::stri_trans_general(raw$Study,"Latin-ASCII")))
if(anyNA(key)||any(!nzchar(key))) stop("Publication title missing; resolve clustering first.")
d <- data.frame(source_excel_row=raw$source_excel_row,comparison_id=paste0("RAW",raw$source_excel_row),
  publication_id_original=raw[["Publication ID"]],article_title=raw$Study,
  publication_cluster=sprintf("TITLE%03d",match(key,unique(key))),
  endpoint=unname(endpoint_map[raw[["Measurement index"]]]),
  endpoint_original=raw[["Measurement index"]],
  group=unname(c(Mussels="Mussels",Oyster="Oysters",Clam="Clams",Scallop="Scallops")[raw[["Shellfish group"]]]),
  setting=trimws(raw[["Study type"]]),season_original=trimws(raw[["Time group"]]),
  n_c=numeric_clean(raw[["n.c"]]),m_c=numeric_clean(raw[["m.c"]]),sd_c=numeric_clean(raw[["sd.c"]]),
  n_t=numeric_clean(raw[["n.e"]]),m_t=numeric_clean(raw[["m.e"]]),sd_t=numeric_clean(raw[["sd.e"]]))
if(anyNA(d$endpoint)||anyNA(d$group)) stop("Unmapped endpoint or bivalve group; inspect the workbook.")
d$season <- ifelse(d$season_original %in% c("Spring","Summer","Autumn","Winter"),d$season_original,NA_character_)
d$numeric_ok <- with(d,is.finite(n_c)&is.finite(n_t)&n_c>=2&n_t>=2&n_c==floor(n_c)&n_t==floor(n_t)&
  is.finite(m_c)&is.finite(m_t)&is.finite(sd_c)&is.finite(sd_t)&sd_c>=0&sd_t>=0&(sd_c>0|sd_t>0))
d$yi <- d$vi <- NA_real_
es <- metafor::escalc(measure="SMD",m1i=m_t,sd1i=sd_t,n1i=n_t,m2i=m_c,sd2i=sd_c,n2i=n_c,
  data=d[d$numeric_ok,],correct=TRUE,vtype="LS")
d$yi[d$numeric_ok] <- es$yi; d$vi[d$numeric_ok] <- es$vi
d$in_scope <- d$endpoint %in% ENDPOINTS
d$disposition <- ifelse(!d$in_scope,"Outside predeclared 11-endpoint scope",
  ifelse(!d$numeric_ok|!is.finite(d$yi)|!is.finite(d$vi)|d$vi<=0,"Invalid numeric input or effect variance","Eligible"))
write_csv(d,"01_row_audit.csv")
write_csv(unique(d[c("publication_cluster","publication_id_original","article_title")]),"02_publication_keys.csv")
base <- d[d$disposition=="Eligible",]
base$endpoint <- factor(base$endpoint,levels=ENDPOINTS)
base$group <- factor(base$group,levels=c("Mussels","Oysters","Clams","Scallops"))
base$setting <- factor(base$setting,levels=c("Aquaculture","Reef","Mesocosm"))
base$season <- factor(base$season,levels=c("Spring","Summer","Autumn","Winter"))
analyses <- list(group=list(label="Bivalve group",levels=levels(base$group)),
  setting=list(label="Study setting",levels=levels(base$setting)),
  season=list(label="Season",levels=levels(base$season)))
warnings_log <- character(); results <- list(); support <- list(); flows <- list(); coefficients <- list()
for(v in names(analyses)) {
  z <- base[!is.na(base[[v]]),]; z[[v]] <- droplevels(z[[v]]); z$endpoint <- droplevels(z$endpoint)
  write_csv(z,paste0("03_model_input_",v,".csv"))
  flows[[v]] <- data.frame(moderator=v,k_raw=nrow(d),k_scope=sum(d$in_scope),k_eligible=nrow(base),
    k_missing_moderator=nrow(base)-nrow(z),k_model=nrow(z),J_model=length(unique(z$publication_cluster)))
  tab <- z %>% group_by(endpoint,category=.data[[v]]) %>% summarise(k=n(),J=n_distinct(publication_cluster),.groups="drop")
  tab$endpoint <- as.character(tab$endpoint); tab$category <- as.character(tab$category)
  support[[v]] <- merge(expand.grid(endpoint=ENDPOINTS,category=analyses[[v]]$levels),tab,all.x=TRUE) %>%
    mutate(k=replace_na(k,0L),J=replace_na(J,0L),moderator=v)
  for(rho in if(RUN_RHO_SENSITIVITY) RHO_VALUES else 0) {
    out <- data.frame(moderator=v,rho=rho,k=nrow(z),J=length(unique(z$publication_cluster)),
      Q=NA_real_,df_Q=NA_real_,p_conventional=NA_real_,F_CR2=NA_real_,df_num=NA_real_,df_denom=NA_real_,
      p_CR2=NA_real_,status_conventional="Not estimable",status_CR2="Not estimable")
    tryCatch({
      f <- reformulate(c("endpoint",v))
      X <- model.matrix(f,z)
      if(qr(X)$rank<ncol(X)) stop("Rank-deficient design: no silent coefficient removal.")
      if(nrow(X)<=ncol(X)) stop("No residual information.")
      V <- diag(z$vi)
      if(rho>0) for(ids in split(seq_len(nrow(z)),z$publication_cluster)) {
        V[ids,ids] <- rho*sqrt(outer(z$vi[ids],z$vi[ids])); diag(V)[ids] <- z$vi[ids]
      }
      message("Fitting ",v,"; rho=",rho,"; k=",nrow(z))
      fit <- withCallingHandlers(metafor::rma.mv(yi,V=V,mods=f,
        random=~1|publication_cluster/comparison_id,data=z,method="REML",sparse=TRUE,test="z"),
        warning=function(w){warnings_log <<- c(warnings_log,paste(v,rho,conditionMessage(w)));invokeRestart("muffleWarning")})
      # Match the term assignment, never select intercepts or endpoint coefficients.
      idx <- which(attr(X,"assign")==2L)
      stopifnot(length(coef(fit))==ncol(X),length(idx)==nlevels(z[[v]])-1L)
      conventional <- anova(fit,btt=idx)
      out$Q <- as.numeric(conventional$QM); out$df_Q <- length(idx)
      out$p_conventional <- as.numeric(conventional$QMp); out$status_conventional <- "Estimated"
      saveRDS(fit,file.path(OUTPUT_DIR,paste0("model_",v,"_rho",rho,".rds")))
      tryCatch({
        vc <- clubSandwich::vcovCR(fit,cluster=z$publication_cluster,type="CR2")
        wt <- clubSandwich::Wald_test(fit,constraints=clubSandwich::constrain_zero(idx),vcov=vc,test="HTZ")
        out$F_CR2 <- wt$Fstat; out$df_num <- wt$df_num; out$df_denom <- wt$df_denom; out$p_CR2 <- wt$p_val
        out$status_CR2 <- if(is.finite(wt$p_val)) "Estimated" else "HTZ undefined: insufficient effective information"
        if(rho==0) {
          ct <- as.data.frame(clubSandwich::coef_test(fit,vcov=vc,test="Satterthwaite"))
          ct$term <- rownames(ct); ct$moderator <- v; coefficients[[v]] <- ct
        }
      },error=function(e) out$status_CR2 <<- conditionMessage(e))
    },error=function(e){out$status_conventional <<- conditionMessage(e);out$status_CR2 <<- conditionMessage(e)})
    results[[paste(v,rho)]] <- out
  }
}
res <- bind_rows(results) %>% group_by(rho) %>% mutate(p_CR2_Holm=p.adjust(p_CR2,"holm"),
  p_conventional_Holm=p.adjust(p_conventional,"holm")) %>% ungroup()
write_csv(res,"04_omnibus_tests.csv"); coverage <- bind_rows(support)
write_csv(coverage,"05_support_k_J.csv"); write_csv(bind_rows(flows),"06_analysis_flow.csv")
if(length(coefficients)) write_csv(bind_rows(coefficients),"07_coefficients_CR2.csv")
writeLines(unique(warnings_log),file.path(OUTPUT_DIR,"model_warnings.txt"))
writeLines(capture.output(sessionInfo()),file.path(OUTPUT_DIR,"sessionInfo.txt"))

# All graphic devices, previews and exports below use R only.
FONT_SCALE <- 1.25  # 1.00 = 原字号，1.25 = 放大 25%

theme_set(
  theme_classic(base_size = 7 * FONT_SCALE, base_family = "Arial") +
    theme(
      text          = element_text(colour = "black"),
      axis.text     = element_text(size = 6.5 * FONT_SCALE, colour = "black"),
      axis.title    = element_text(size = 7 * FONT_SCALE),
      plot.title    = element_text(size = 8 * FONT_SCALE, face = "bold"),
      plot.subtitle = element_text(size = 6.5 * FONT_SCALE),
      legend.text   = element_text(size = 6.5 * FONT_SCALE, colour = "black"),
      legend.title  = element_text(size = 7 * FONT_SCALE, colour = "black"),
      plot.margin   = margin(5, 5, 5, 5)
    )
)
primary <- res[res$rho==0,]
bars <- primary %>% select(moderator,p_conventional,p_CR2) %>%
  pivot_longer(starts_with("p_"),names_to="method",values_to="p") %>%
  mutate(moderator=factor(moderator,levels=names(analyses)),
    method=factor(method,levels=c("p_conventional","p_CR2"),labels=c("Conventional","CR2 (publication-clustered)")),
    logp=ifelse(is.finite(p),-log10(pmax(p,.Machine$double.xmin)),NA_real_))
top <- max(c(bars$logp, -log10(.05)),na.rm=TRUE)*1.22
bars$label <- ifelse(is.finite(bars$p),format.pval(bars$p,digits=2,eps=1e-3),"NE")
pa <- ggplot(bars,aes(moderator,logp,fill=method))+
  geom_col(position=position_dodge(.76),width=.67,na.rm=TRUE)+
  geom_hline(yintercept=-log10(.05),linetype="dashed",linewidth=.3)+
  geom_text(aes(y=ifelse(is.na(logp),0.15,logp+.18),label=label),position=position_dodge(.76),
            size = 2.2 * FONT_SCALE, colour = "black", show.legend = FALSE)+
  scale_fill_manual(values=c("#7D7D78","#5381b1"),drop=FALSE)+
  scale_x_discrete(labels=c(group="Bivalve\ngroup",setting="Study\nsetting",season="Season"))+
  scale_y_continuous(limits=c(0,top),expand=expansion(mult=c(0,.02)))+
  labs(title="A  Categorical moderator tests",subtitle="Separate models adjusted for endpoint; dashed line: P = 0.05",
    x=NULL,y=expression(-log[10](P)),fill=NULL)+
  theme(legend.position="inside",legend.position.inside=c(.98,.98),legend.justification=c(1,1),
        legend.key.size=grid::unit(2.5,"mm"),legend.background=element_rect(fill="white",colour=NA),
        axis.title.y = element_text(size = 8 * FONT_SCALE))
ep_labels <- c(
  NH4_flux          = "NH\u2084\u207A flux",
  NH4_concentration = "NH\u2084\u207A concentration",
  PO4_flux          = "PO\u2084\u00B3\u207B flux",
  N2_flux_method_unverified = "N\u2082-labelled flux*",
  NO3_flux          = "NO\u2083\u207B flux",
  NO2_flux          = "NO\u2082\u207B flux",
  NOx_flux          = "NO\u2093 flux",
  O2_flux           = "O\u2082 flux",
  CH4_flux          = "CH\u2084 flux",
  N2O_flux          = "N\u2082O flux",
  CO2_flux          = "CO\u2082 flux"
)
heat <- function(v,i) {
  z <- coverage[coverage$moderator==v,]
  z$endpoint <- factor(z$endpoint,levels=rev(ENDPOINTS))
  z$category <- factor(z$category,levels=analyses[[v]]$levels)
  z$label <- ifelse(z$k==0,"0",paste0(z$k,"/",z$J))
  ggplot(z,aes(category,endpoint))+
    geom_tile(aes(fill=log10(J+1)),width=.95,height=.95)+
    geom_text(aes(label = label), size = 2.2 * FONT_SCALE, colour = "black"))+
    scale_fill_gradient2(
      low      = "#FDB3A1",  # 负值颜色
      mid      = "#FBFAFE",  # 零值附近颜色
      high     = "#5381B1",  # 正值颜色
      midpoint = 0,
      limits   = c(-max_abs, max_abs),
      na.value = "#EAECEF",  # 无数据组合的颜色
      name     = "Fitted g"
    ) +
    scale_y_discrete(labels=if(i==1) ep_labels else function(x) rep("",length(x)),drop=FALSE)+
    scale_x_discrete(drop=FALSE)+
    labs(title=if(i==1) "B  Evidence coverage" else " ",subtitle=analyses[[v]]$label,x=NULL,y=NULL)+
    theme(axis.line=element_blank(),axis.ticks=element_blank(),axis.text.x=element_text(angle=55,hjust=1,size=6.3),
      plot.margin=margin(5,4,5,4))
}
fig <- pa+heat("group",1)+heat("setting",2)+heat("season",3)+
  plot_layout(widths=c(1.65,1,1,1))+
  plot_annotation(caption="Coverage cells: k effect estimates / J publications; darker = more publications; 0 = no observations. N2*: method unverified.\nP labels are unadjusted; Holm-adjusted P, CR2 degrees of freedom and correlation sensitivity are in the result tables.",
    theme=theme(plot.caption=element_text(size=6.5,hjust=0),plot.caption.position="plot"))
prefix <- file.path(OUTPUT_DIR,"FigureS3_categorical_robustness")
# Required local helper measures final panel rectangles. No SVG output is generated.
helper <- file.path(SCRIPT_DIR,"panel_alignment.R")
if(file.exists(helper)) {
  source(helper)
  require_patchwork_panel_alignment(fig,paste0(prefix,".alignment-layout.json"),paste0(prefix,".alignment.json"),
    WIDTH_MM/25.4,HEIGHT_MM/25.4,audit_script=file.path(SCRIPT_DIR,"audit_panel_alignment.py"),
    panel_ids=c("a","b_group","b_setting","b_season"),
    row_groups=list(c("a","b_group","b_setting","b_season")),
    exemptions=list(list(panels="a",checks=c("panel-width","horizontal-gutter"),
      reason="Wider test panel and deliberate section gap accommodate endpoint row labels at the first heatmap.")))
} else warning("Alignment helper missing; rendered alignment has not been measured.")
ggsave(paste0(prefix,".pdf"),fig,width=WIDTH_MM,height=HEIGHT_MM,units="mm",device=grDevices::cairo_pdf,family="Arial")
ggsave(paste0(prefix,".png"),fig,width=WIDTH_MM,height=HEIGHT_MM,units="mm",dpi=DPI,device=ragg::agg_png,bg="white")
ggsave(paste0(prefix,".tiff"),fig,width=WIDTH_MM,height=HEIGHT_MM,units="mm",dpi=DPI,device=ragg::agg_tiff,compression="lzw",bg="white")
cat("\nResults and PNG/TIFF/PDF: ",OUTPUT_DIR,"\n")
print(primary)
