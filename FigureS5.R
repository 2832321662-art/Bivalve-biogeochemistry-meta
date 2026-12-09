# Figure S5: exploratory moderator coefficients, rebuilt from the original Excel.
# Open as UTF-8 in RStudio and run all. Raw data are never overwritten.
# Positive g means treatment minus control; it does not mean ecological benefit.
try(Sys.setlocale("LC_CTYPE", "Chinese (Simplified)_China.utf8"), silent=TRUE)
options(stringsAsFactors=FALSE)
INPUT_FILE <- "D:/2026/AA综述数据挖掘/New-Stata extraction-20261027.xlsx"
SHEET <- "Merge"
OUTPUT_DIR <- file.path(dirname(INPUT_FILE), "outputs", "figureS5_R_20261029", "results")
# Existing manuscript Figure 2/3 outcome set; NULL uses all mapped outcomes.
ENDPOINTS <- c("NH4_flux", "NH4_concentration", "PO4_flux", "N2_flux_method_unverified",
              "NO3_flux", "NO2_flux", "NOx_flux", "O2_flux", "CH4_flux", "N2O_flux", "CO2_flux")
REFERENCE_ENDPOINT <- "NH4_flux"
REFERENCE_GROUP <- "Oysters"
REFERENCE_SETTING <- "Aquaculture"
CI_MODE <- "model" # "model": normal Wald 95% CI, as in reference; "CR2": cluster robust t CI.
# CR2 intervals/df/p are exported regardless of CI_MODE. No silent fallback.
RHO <- 0 # Working within-publication sampling-error correlation; 0 is diagonal V.
# To investigate dependence rerun with 0.3/0.6 and a different OUTPUT_DIR.
DPI <- 600
WIDTH_IN <- 15.0    # 整图宽度（英寸）
HEIGHT_IN <- 7.5    # 整图高度（英寸）
FONT_SCALE <- 1.25  # 全图文字放大 25%
POINT_SIZE <- 2.2   # 圆点大小
POINT_ALPHA <- 0.80 # 圆点不透明度，范围 0–1
PANEL_GAP_PT <- 6   # A–B 和 B–C 之间额外增加的间距（pt）
RUN_QA <- TRUE # Requires bundled panel_alignment.R and Python auditor.
BASE_DIR <- dirname(OUTPUT_DIR)
pkgs <- c("readxl","stringi","dplyr","metafor","clubSandwich","ggplot2","patchwork","ragg","jsonlite")
missing <- pkgs[!vapply(pkgs,requireNamespace,logical(1),quietly=TRUE)]
if(length(missing)) stop("Install first: install.packages(c(",paste(sprintf('"%s"',missing),collapse=","),"))")
suppressPackageStartupMessages({library(dplyr);library(ggplot2);library(patchwork)})
dir.create(OUTPUT_DIR,recursive=TRUE,showWarnings=FALSE)
stopifnot(CI_MODE %in% c("model","CR2"),RHO>=0,RHO<1,
          WIDTH_IN > 0, HEIGHT_IN > 0, FONT_SCALE > 0,
          POINT_SIZE > 0, POINT_ALPHA >= 0, POINT_ALPHA <= 1, PANEL_GAP_PT >= 0)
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
 s <- gsub("\u2212","-",s,fixed=TRUE)
 thousands <- grepl("^[+-]?[0-9]{1,3}(,[0-9]{3})+(\\.[0-9]+)?$",s)
 s[thousands] <- gsub(",","",s[thousands],fixed=TRUE)
 suppressWarnings(as.numeric(s))
}
write_csv <- function(x,name) {
 con<-file(file.path(OUTPUT_DIR,name),open="w",encoding="UTF-8")
 on.exit(close(con));cat("\ufeff",file=con)
 write.table(x,con,sep=",",row.names=FALSE,na="",qmethod="double")
}
raw <- as.data.frame(readxl::read_excel(INPUT_FILE,sheet=SHEET,col_types="text"))
required<-c("Study","Shellfish group","Study type","Measurement index","n.c","m.c","sd.c","n.e","m.e","sd.e","Publication ID")
if(length(setdiff(required,names(raw)))) stop("Missing columns: ",paste(setdiff(required,names(raw)),collapse=", "))
raw$source_excel_row <- seq_len(nrow(raw))+1L
raw <- raw[rowSums(!is.na(raw[required]) & raw[required]!="")>0,]
key<-gsub("[^a-z0-9]","",tolower(stringi::stri_trans_general(raw$Study,"Latin-ASCII")))
if(anyNA(key)||any(!nzchar(key))) stop("Missing study titles; publication clusters cannot be determined.")
group_map<-c(Oyster="Oysters",Mussels="Mussels",Clam="Clams",Scallop="Scallops")
d<-data.frame(source_excel_row=raw$source_excel_row,comparison_id=sprintf("RAW%04d",raw$source_excel_row),
 publication_cluster=sprintf("TITLE%03d",match(key,unique(key))),publication_id_original=raw[["Publication ID"]],
 article_title=raw$Study,endpoint=unname(endpoint_map[raw[["Measurement index"]]]),
 original_endpoint=raw[["Measurement index"]],bivalve_group=unname(group_map[raw[["Shellfish group"]]]),
 setting=trimws(raw[["Study type"]]),
 n_c=numeric_clean(raw[["n.c"]]),mean_c=numeric_clean(raw[["m.c"]]),sd_c=numeric_clean(raw[["sd.c"]]),
 n_t=numeric_clean(raw[["n.e"]]),mean_t=numeric_clean(raw[["m.e"]]),sd_t=numeric_clean(raw[["sd.e"]]))
if(anyNA(d$endpoint)||anyNA(d$bivalve_group)) stop("Unmapped endpoint/group; update maps before fitting.")
if(any(!d$setting %in% c("Aquaculture","Reef","Mesocosm"))) stop("Unmapped setting.")
d$numeric_ok<-with(d,is.finite(n_c)&is.finite(n_t)&n_c>=2&n_t>=2&n_c==floor(n_c)&n_t==floor(n_t)&
 is.finite(mean_c)&is.finite(mean_t)&is.finite(sd_c)&is.finite(sd_t)&sd_c>=0&sd_t>=0&(sd_c>0|sd_t>0))
d$yi<-d$vi<-NA_real_
es<-metafor::escalc(measure="SMD",m1i=mean_t,sd1i=sd_t,n1i=n_t,m2i=mean_c,sd2i=sd_c,n2i=n_c,
 data=d[d$numeric_ok,],correct=TRUE,vtype="LS")
d$yi[d$numeric_ok]<-es$yi;d$vi[d$numeric_ok]<-es$vi
if(is.null(ENDPOINTS)) ENDPOINTS<-unique(d$endpoint)
if(!all(ENDPOINTS %in% d$endpoint)) stop("Unknown requested outcomes.")
d$exclusion_reason<-ifelse(!d$numeric_ok,"Missing/invalid n, mean or SD",
 ifelse(!is.finite(d$yi)|!is.finite(d$vi)|d$vi<=0,"Invalid computed effect/variance",
 ifelse(!d$endpoint %in% ENDPOINTS,"Outside existing manuscript Figure 2/3 outcome set","")))
write_csv(d,"01_all_records_audit.csv")
write_csv(d[d$exclusion_reason!="",],"02_excluded_records.csv")
input<-d[d$exclusion_reason=="",]
input$endpoint<-factor(input$endpoint,levels=c(REFERENCE_ENDPOINT,setdiff(ENDPOINTS,REFERENCE_ENDPOINT)))
input$bivalve_group<-factor(input$bivalve_group,levels=c(REFERENCE_GROUP,setdiff(c("Oysters","Mussels","Clams","Scallops"),REFERENCE_GROUP)))
input$setting<-factor(input$setting,levels=c(REFERENCE_SETTING,setdiff(c("Aquaculture","Reef","Mesocosm"),REFERENCE_SETTING)))
if(anyNA(input$endpoint)||anyNA(input$bivalve_group)||anyNA(input$setting)) stop("Invalid reference level.")
for(v in c("endpoint","bivalve_group","setting")) if(any(table(input[[v]])==0)) stop("Empty factor level in ",v)
write_csv(input,"03_model_input.csv")
write_csv(unique(d[c("publication_cluster","publication_id_original","article_title")]),"04_publication_key.csv")
coverage<-input %>% group_by(endpoint,bivalve_group,setting) %>% summarise(k=n(),J=n_distinct(publication_cluster),.groups="drop")
write_csv(coverage,"05_joint_coverage_observed.csv")
support<-bind_rows(lapply(c("endpoint","bivalve_group","setting"),function(v)
 input %>% group_by(level=.data[[v]]) %>% summarise(k=n(),J=n_distinct(publication_cluster),.groups="drop") %>% mutate(variable=v)))
write_csv(support,"06_level_support.csv")
forms<-list(A=~bivalve_group+endpoint,B=~setting+endpoint,C=~bivalve_group+setting+endpoint)
titles<-c(A="Bivalve group",B="Study setting",C="Mutually adjusted")
models<-list(); tables<-list(); warning_log<-character()
for(id in names(forms)) {
 X<-model.matrix(forms[[id]],input)
 if(qr(X)$rank<ncol(X)) stop("Rank-deficient design in model ",id,"; inspect joint coverage.")
 V<-input$vi
 if(RHO>0) {
  V<-diag(input$vi)
  for(ii in split(seq_len(nrow(input)),input$publication_cluster)) {
   V[ii,ii]<-RHO*sqrt(outer(input$vi[ii],input$vi[ii]));diag(V)[ii]<-input$vi[ii]
  }
 }
 message("Fitting model ",id,": ",nrow(input)," records; ",length(unique(input$publication_cluster))," publications")
 fit<-withCallingHandlers(metafor::rma.mv(yi,V=V,mods=forms[[id]],data=input,
  random=~1|publication_cluster/comparison_id,method="REML",test="z",sparse=TRUE),
  warning=function(w) {warning_log<<-c(warning_log,paste(id,conditionMessage(w)));invokeRestart("muffleWarning")})
 models[[id]]<-fit
 tab<-data.frame(model=id,term=names(coef(fit)),estimate=as.numeric(coef(fit)),se_model=fit$se,
  lower_model=fit$ci.lb,upper_model=fit$ci.ub,p_model=fit$pval,k=nrow(input),J=length(unique(input$publication_cluster)),
  se_cr2=NA_real_,df_cr2=NA_real_,lower_cr2=NA_real_,upper_cr2=NA_real_,p_cr2=NA_real_,cr2_status="not computed")
 tab<-tryCatch({
  vr<-clubSandwich::vcovCR(fit,cluster=input$publication_cluster,type="CR2")
  ct<-clubSandwich::coef_test(fit,vcov=vr,test="Satterthwaite")
  tab$se_cr2<-sqrt(diag(vr));tab$df_cr2<-ct$df_Satt;tab$p_cr2<-ct$p_Satt
  crit<-qt(.975,tab$df_cr2)
  tab$lower_cr2<-tab$estimate-crit*tab$se_cr2;tab$upper_cr2<-tab$estimate+crit*tab$se_cr2
  tab$cr2_status<-ifelse(!is.finite(crit),"unavailable",ifelse(tab$df_cr2<4,"exploratory: df < 4","estimated"));tab
 },error=function(e) {tab$cr2_status<-conditionMessage(e);tab})
 tables[[id]]<-tab
 capture.output(summary(fit),file=file.path(OUTPUT_DIR,paste0("model_",id,".txt")))
}
results<-bind_rows(tables)
write_csv(results,"07_full_model_coefficients.csv")
saveRDS(models,file.path(OUTPUT_DIR,"models.rds"))
writeLines(unique(warning_log),file.path(OUTPUT_DIR,"model_warnings.txt"))
capture.output(sessionInfo(),file=file.path(OUTPUT_DIR,"sessionInfo.txt"))
plotdat<-results %>% filter(term!="intrcpt")
plotdat$kind<-ifelse(grepl("^bivalve_group",plotdat$term),"Bivalve group",ifelse(grepl("^setting",plotdat$term),"Study setting","Endpoint"))
plotdat$label<-plotdat$term
for(i in seq_len(nrow(plotdat))) {
 t<-plotdat$term[i]
 plotdat$label[i]<-if(grepl("^bivalve_group",t)) paste0(sub("^bivalve_group","",t)," (vs ",REFERENCE_GROUP,")") else
  if(grepl("^setting",t)) paste0(sub("^setting","",t)," (vs ",REFERENCE_SETTING,")") else {
   e<-sub("^endpoint","",t); label<-unname(endpoint_labels[e]);if(is.na(label)) label<-e
   label<-sub(" (method unverified)","*",label,fixed=TRUE);label
  }
}
plotdat$low_df<-!is.finite(plotdat$df_cr2)|plotdat$df_cr2<4
plotdat$label<-paste0(plotdat$label,ifelse(plotdat$low_df," [low df]",""))
plotdat$lower<-if(CI_MODE=="model") plotdat$lower_model else plotdat$lower_cr2
plotdat$upper<-if(CI_MODE=="model") plotdat$upper_model else plotdat$upper_cr2
if(any(!is.finite(plotdat$lower)|!is.finite(plotdat$upper))) stop("Selected intervals unavailable; inspect coefficient table. No fallback applied.")
write_csv(plotdat,"08_plotted_coefficients.csv")
cols<-c("Bivalve group"="#17899A","Study setting"="#B64E32","Endpoint"="#80817B")
# One shared linear axis permits direct comparison between the three models.
xr<-range(c(0,plotdat$lower,plotdat$upper)); xr<-xr+c(-1,1)*diff(xr)*.06
plots<-lapply(names(forms),function(id) {
 z<-plotdat[plotdat$model==id,];z$y<-rev(seq_len(nrow(z)))
 ggplot(z,aes(x=estimate,y=y,colour=kind))+
  geom_vline(xintercept=0,linetype="dashed",colour="#AEAEAE",linewidth=.35)+
  geom_segment(aes(x=lower,xend=upper,yend=y),linewidth=.45)+
  geom_point(size = POINT_SIZE, alpha = POINT_ALPHA)+
  scale_color_manual(values=cols,limits=names(cols),drop=FALSE)+
  scale_y_continuous(breaks=z$y,labels=z$label,expand=expansion(add=.65))+
  scale_x_continuous(limits=xr,breaks=scales::breaks_pretty(n=4))+
  labs(title=sprintf("%s\n(k = %s; %s publications)",titles[id],nrow(input),length(unique(input$publication_cluster))),
   x="Coefficient (g units) + 95% CI",y=NULL,colour=NULL)+
   theme_classic(base_size = 9 * FONT_SCALE, base_family = "Arial") +
   theme(
     text = element_text(colour = "black"),
     
     axis.ticks.y = element_blank(),
     axis.text.x  = element_text(size = 8 * FONT_SCALE, colour = "black"),
     axis.text.y  = element_text(size = 8 * FONT_SCALE, colour = "black"),
     axis.title.x = element_text(size = 8 * FONT_SCALE,
                                 margin = margin(t = 7)),
     
     plot.title = element_text(size = 10 * FONT_SCALE, face = "bold",
                               hjust = 0.5, margin = margin(b = 10)),
     plot.tag   = element_text(size = 12 * FONT_SCALE, face = "bold"),
     
     legend.position = "bottom",
     legend.text     = element_text(size = 8 * FONT_SCALE, colour = "black"),
     
     axis.line   = element_line(linewidth = 0.35),
     plot.margin = margin(6, 8, 6, 6)
   )
})
# Equal plotting widths; identical reserved y-label space makes gutters equal.
probe<-tempfile(fileext=".pdf")
grDevices::cairo_pdf(probe,width=WIDTH_IN,height=HEIGHT_IN,family="Arial")
grobs<-lapply(plots,ggplotGrob)
leftwidth<-vapply(grobs,function(g) {
 l<-g$layout$l[g$layout$name=="panel"]
 grid::convertWidth(sum(g$widths[seq_len(l-1)]),"pt",valueOnly=TRUE)
},numeric(1))
dev.off();unlink(probe)
plots <- lapply(seq_along(plots), function(i) {
 gap <- if (i < length(plots)) PANEL_GAP_PT else 0
 plots[[i]] + theme(plot.margin = margin(
   t = 6, r = 14 + gap, b = 6, l = 6 + max(leftwidth) - leftwidth[i], unit = "pt"
 ))
})
plots[[1]]<-plots[[1]]+guides(colour="none")
plots[[2]]<-plots[[2]]+guides(colour="none")
fig<-wrap_plots(plots,nrow=1,guides="collect")+plot_annotation(tag_levels="A",
 caption=paste0(if(CI_MODE=="model") "Model-based Wald intervals; publication-clustered CR2 results in accompanying table." else "Publication-clustered CR2 t intervals.",
 "\nEndpoint reference: ammonium flux. [low df]: CR2 df < 4 or unavailable. * N2 method unverified."),
 theme=theme(plot.caption=element_text(size=8 * FONT_SCALE,colour="black",hjust=0),
 plot.background=element_rect(fill="white",colour=NA),plot.margin=margin(10,12,10,12))) & theme(legend.position="bottom",
 plot.background=element_rect(fill="white",colour=NA),legend.background=element_blank(),
 legend.box.background=element_blank(),panel.background=element_rect(fill="white",colour=NA))
HEIGHT_IN<-max(HEIGHT_IN,3.5+.22*max(vapply(tables,nrow,integer(1))))
if(RUN_QA) {
 source(file.path(BASE_DIR,"panel_alignment.R"))
 require_patchwork_panel_alignment(fig,manifest_path=file.path(OUTPUT_DIR,"panel_layout.json"),
  report_path=file.path(OUTPUT_DIR,"panel_alignment.json"),width_in=WIDTH_IN,height_in=HEIGHT_IN,
  audit_script=file.path(BASE_DIR,"audit_panel_alignment.py"),strict=TRUE)
}
stem<-file.path(OUTPUT_DIR,"Figure_S5")
ragg::agg_png(paste0(stem,".png"),width=WIDTH_IN,height=HEIGHT_IN,units="in",res=DPI);print(fig);dev.off()
ragg::agg_tiff(paste0(stem,".tiff"),width=WIDTH_IN,height=HEIGHT_IN,units="in",res=DPI,compression="lzw");print(fig);dev.off()
grDevices::cairo_pdf(paste0(stem,".pdf"),width=WIDTH_IN,height=HEIGHT_IN,family="Arial");print(fig);dev.off()
message("Saved PNG, TIFF, PDF and complete audit tables to ",OUTPUT_DIR)
