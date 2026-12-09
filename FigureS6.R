# Figure S6: exploratory study-grouped held-out predictions and residuals.
# RStudio: open as UTF-8, click Source. Source workbook is never overwritten.
# References and assumptions: see README_运行与解释.md.
invisible(try(Sys.setlocale("LC_CTYPE", "Chinese_China.utf8"), silent=TRUE))
PROJECT <- "D:/2026/AA综述数据挖掘"
SCRIPT_DIR <- file.path(PROJECT, "outputs/figureS6_R_20261029")
INPUT <- file.path(PROJECT, "New-Stata extraction-20261027.xlsx")
OUT <- "D:/2026/AA综述数据挖掘/outputs/figureS6_R_20261029/results"

# 保留这句，自动创建目录
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
dir.create(OUT, recursive=TRUE, showWarnings=FALSE)
.libPaths(c(file.path(SCRIPT_DIR,"R_library"), .libPaths()))
PKGS <- c("readxl","stringi","metafor","glmnet","ranger","xgboost",
          "dplyr","ggplot2","patchwork","ragg","jsonlite")
missing <- PKGS[!vapply(PKGS,requireNamespace,logical(1),quietly=TRUE)]
if(length(missing)) stop("Install packages first: install.packages(c(",
  paste(sprintf('"%s"',missing),collapse=","),"))")
suppressPackageStartupMessages({library(dplyr);library(ggplot2);library(patchwork)})
source(file.path(SCRIPT_DIR,"endpoint_mapping.R"),encoding="UTF-8")
SEED <- 20261029L
ENDPOINTS <- c("NH4_flux","NH4_concentration","PO4_flux","N2_flux_method_unverified",
               "NO3_flux","NO2_flux","NOx_flux","O2_flux","CH4_flux","N2O_flux","CO2_flux")
PREDICTORS <- c("bivalve","setting","season")
# Change only after a scientific decision; no automatic deletion of outliers.
# Optional adjudication CSV: source_excel_row, include (TRUE/FALSE), reason,
# canonical_study_id. All raw rows must occur exactly once if supplied.
ADJUDICATION_CSV <- ""
RUN_MODELS <- Sys.getenv("S6_REDRAW", "0") != "1" # FALSE redraws checked cached predictions.
WIDTH_MM <- 240; HEIGHT_MM <- 285; DPI <- 600
write_csv <- function(x,name) write.csv(x,file.path(OUT,name),row.names=FALSE,
                                       fileEncoding="UTF-8",na="")
num <- function(x) {
  z <- stringi::stri_trans_nfkc(trimws(as.character(x)))
  z <- gsub("\u2212","-",z,fixed=TRUE)
  thousand <- grepl("^[+-]?[0-9]{1,3}(,[0-9]{3})+(\\.[0-9]+)?$",z)
  z[thousand] <- gsub(",","",z[thousand],fixed=TRUE)
  suppressWarnings(as.numeric(z))
}
cat_clean <- function(x) {x<-trimws(as.character(x));x[is.na(x)|x==""]<-"Missing";x}
raw <- as.data.frame(readxl::read_excel(INPUT,sheet="Merge",col_types="text"))
required <- c("Study","Shellfish group","Study type","Time group","Measurement index",
              "n.c","m.c","sd.c","n.e","m.e","sd.e","Publication ID")
stopifnot(all(required %in% names(raw)))
raw$source_excel_row <- seq_len(nrow(raw))+1L
raw <- raw[rowSums(!is.na(raw[required]) & raw[required]!="")>0,]
key <- gsub("[^a-z0-9]","",tolower(stringi::stri_trans_general(raw$Study,"Latin-ASCII")))
if(anyNA(key)||any(!nzchar(key))) stop("Missing publication title; grouping unsafe.")
d <- data.frame(source_excel_row=raw$source_excel_row,
  comparison_id=sprintf("RAW%04d",raw$source_excel_row),title=raw$Study,
  original_publication_id=raw[["Publication ID"]],
  study=paste0("TITLE",sprintf("%03d",match(key,sort(unique(key))))),
  endpoint=unname(endpoint_map[raw[["Measurement index"]]]),
  original_endpoint=raw[["Measurement index"]],
  bivalve=cat_clean(raw[["Shellfish group"]]),setting=cat_clean(raw[["Study type"]]),
  season=cat_clean(raw[["Time group"]]),
  nc=num(raw[["n.c"]]),mc=num(raw[["m.c"]]),sc=num(raw[["sd.c"]]),
  nt=num(raw[["n.e"]]),mt=num(raw[["m.e"]]),st=num(raw[["sd.e"]]))
if(anyNA(d$endpoint)) stop("Unmapped endpoints; update endpoint_mapping.R explicitly.")
d$include <- TRUE; d$adjudication_reason <- "Raw extraction; source eligibility not fully adjudicated"
if(nzchar(ADJUDICATION_CSV)) {
  a<-read.csv(ADJUDICATION_CSV,check.names=FALSE)
  stopifnot(all(c("source_excel_row","include","reason","canonical_study_id") %in% names(a)),
    !anyDuplicated(a$source_excel_row),setequal(a$source_excel_row,d$source_excel_row))
  a<-a[match(d$source_excel_row,a$source_excel_row),]
  d$include<-as.logical(a$include);d$adjudication_reason<-as.character(a$reason)
  stopifnot(!anyNA(d$include),!anyNA(a$canonical_study_id),all(nzchar(a$canonical_study_id)))
  d$study<-as.character(a$canonical_study_id)
}
d$numeric_ok <- with(d,is.finite(nc)&is.finite(nt)&nc>=2&nt>=2&nc==floor(nc)&nt==floor(nt)&
  is.finite(mc)&is.finite(mt)&is.finite(sc)&is.finite(st)&sc>=0&st>=0&(sc>0|st>0))
d$g<-d$vi<-NA_real_
e<-metafor::escalc(measure="SMD",m1i=d$mt[d$numeric_ok],sd1i=d$st[d$numeric_ok],
  n1i=d$nt[d$numeric_ok],m2i=d$mc[d$numeric_ok],sd2i=d$sc[d$numeric_ok],n2i=d$nc[d$numeric_ok])
d$g[d$numeric_ok]<-e$yi;d$vi[d$numeric_ok]<-e$vi
d$use <- d$include & d$numeric_ok & is.finite(d$g)&is.finite(d$vi)&d$vi>0 & d$endpoint %in% ENDPOINTS
d$exclusion <- ifelse(!d$include,"Adjudicated exclusion",ifelse(!d$numeric_ok|!is.finite(d$g)|!is.finite(d$vi)|d$vi<=0,
  "Invalid n/mean/SD or computed effect",ifelse(!d$endpoint %in% ENDPOINTS,"Outside declared 11-endpoint scope","Retained")))
write_csv(d,"01_all_raw_audit.csv")
write_csv(unique(d[c("study","original_publication_id","title")]),"02_publication_key.csv")
dat<-d[d$use,];stopifnot(!anyDuplicated(dat$comparison_id))
counts<-d %>% group_by(endpoint) %>% summarise(n_raw=n(),n_retained=sum(use),
  studies=n_distinct(study[use]),g_min=if(any(use))min(g[use])else NA_real_,
  g_max=if(any(use))max(g[use])else NA_real_,.groups="drop")
write_csv(counts,"03_endpoint_counts.csv");write_csv(dat,"04_model_input.csv")
# Equal total weight per publication, independently recomputed in each training set.
weights_study <- function(z) {w<-1/as.numeric(table(z$study)[z$study]);w/mean(w)}
fold_map <- function(study,k,seed) {
  ids<-sort(unique(study));set.seed(seed)
  setNames(rep(seq_len(min(k,length(ids))),length.out=length(ids)),sample(ids))
}
# Categories and centering/scaling are learned on training data only.
# A novel category is all-zero encoded and flagged; it is not an estimated category effect.
encode <- function(train,test) {
  make<-function(z,lev) do.call(cbind,lapply(names(lev),function(v) {
    m<-outer(z[[v]],lev[[v]],FUN="==");storage.mode(m)<-"double";m
  }))
  lev<-lapply(train[PREDICTORS],function(x)sort(unique(x)))
  x<-make(train,lev);xt<-make(test,lev)
  if(is.null(dim(x)))x<-matrix(x,nrow=nrow(train))
  if(is.null(dim(xt)))xt<-matrix(xt,nrow=nrow(test))
  keep<-apply(x,2,function(v)length(unique(v))>1)
  x<-x[,keep,drop=FALSE];xt<-xt[,keep,drop=FALSE]
  if(!ncol(x)) {x<-matrix(0,nrow(train),2);xt<-matrix(0,nrow(test),2)}
  if(ncol(x)==1) {x<-cbind(x,0);xt<-cbind(xt,0)}
  mu<-colMeans(x);ss<-apply(x,2,sd);ss[!is.finite(ss)|ss==0]<-1
  list(x=sweep(sweep(x,2,mu),2,ss,"/"),xt=sweep(sweep(xt,2,mu),2,ss,"/"),
    novel=vapply(seq_len(nrow(test)),function(i)any(vapply(PREDICTORS,
      function(v)!test[[v]][i] %in% lev[[v]],logical(1))),logical(1)))
}
GRIDS <- list(
  `Elastic Net`=expand.grid(alpha=c(0.1,0.9),lambda=c(0.01,0.1,1)),
  `Random Forest`=expand.grid(mtry_fraction=c(0.5,1),node=c(5,10)),
  XGBoost=expand.grid(depth=c(1L,2L),rounds=c(100L,200L)))
fit_predict <- function(train,test,model,p,seed) {
  z<-encode(train,test);w<-weights_study(train);mu<-weighted.mean(train$g,w)
  # Inner folds can contain no varying moderators: the estimable model is intercept-only.
  if(!any(apply(z$x,2,sd)>0)) return(rep(mu,nrow(test)))
  sy<-sqrt(weighted.mean((train$g-mu)^2,w))
  if(!is.finite(sy)||sy<1e-10) return(rep(mu,nrow(test)))
  y<-(train$g-mu)/sy
  set.seed(seed)
  if(model=="Elastic Net") {
    f<-glmnet::glmnet(z$x,y,weights=w,alpha=p$alpha,lambda=p$lambda,
                      standardize=FALSE,intercept=TRUE)
    pred<-as.numeric(predict(f,newx=z$xt,s=p$lambda))
  } else if(model=="Random Forest") {
    f<-ranger::ranger(x=as.data.frame(z$x),y=y,case.weights=w,num.trees=300L,
      mtry=max(1L,floor(ncol(z$x)*p$mtry_fraction)),min.node.size=p$node,
      max.depth=4L,num.threads=1L,seed=seed)
    pred<-as.numeric(predict(f,data=as.data.frame(z$xt))$predictions)
  } else {
    f<-xgboost::xgb.train(params=list(objective="reg:squarederror",eta=0.05,
      max_depth=as.integer(p$depth),subsample=1,colsample_bytree=1,nthread=1L,seed=seed),
      data=xgboost::xgb.DMatrix(z$x,label=y,weight=w),nrounds=as.integer(p$rounds),verbose=0)
    pred<-as.numeric(predict(f,xgboost::xgb.DMatrix(z$xt)))
  }
  mu+sy*pred
}
prediction_rows<-list();tuning_rows<-list();fold_rows<-list();status_rows<-list()
cache<-file.path(OUT,"heldout_cache.rds")
input_signature<-list(md5=unname(tools::md5sum(INPUT)),adjudication=if(nzchar(ADJUDICATION_CSV))
  unname(tools::md5sum(ADJUDICATION_CSV))else "none",endpoints=ENDPOINTS,predictors=PREDICTORS,
  seed=SEED,grids=GRIDS)
if(RUN_MODELS) {
 for(ep in ENDPOINTS) {
  z<-dat[dat$endpoint==ep,];J<-length(unique(z$study))
  message(ep,": n=",nrow(z),"; publications=",J)
  if(J<3L) {status_rows[[length(status_rows)+1]]<-data.frame(endpoint=ep,model="All",
    outer_fold=NA_integer_,status="Not fitted: fewer than 3 publications");next}
  outer<-fold_map(z$study,5L,SEED+match(ep,ENDPOINTS))
  fold_rows[[length(fold_rows)+1]]<-data.frame(endpoint=ep,study=names(outer),outer_fold=unname(outer))
  for(fold in sort(unique(outer))) {
   tr<-z[outer[z$study]!=fold,];te<-z[outer[z$study]==fold,]
   stopifnot(!any(tr$study %in% te$study))
   base<-weighted.mean(tr$g,weights_study(tr));rowbase<-mean(tr$g)
   add<-function(model,pred,novel=FALSE) data.frame(endpoint=ep,outer_fold=fold,
    comparison_id=te$comparison_id,source_excel_row=te$source_excel_row,study=te$study,
    observed=te$g,predicted=pred,residual=te$g-pred,model=model,
    baseline=base,row_mean_baseline=rowbase,novel_category=novel)
   prediction_rows[[length(prediction_rows)+1]]<-add("Mean baseline",rep(base,nrow(te)))
   ntr<-length(unique(tr$study))
   for(model in names(GRIDS)) {
    if(ntr<3L && model=="Elastic Net") {
     status_rows[[length(status_rows)+1]]<-data.frame(endpoint=ep,model=model,
      outer_fold=fold,status="Not fitted: fewer than 3 training publications for inner tuning");next}
    grid<-GRIDS[[model]];loss<-rep(NA_real_,nrow(grid))
    if(ntr>=3L) {
     inn<-fold_map(tr$study,3L,SEED+fold)
     for(h in seq_len(nrow(grid))) {
      pp<-rep(NA_real_,nrow(tr))
      for(k in sort(unique(inn))) {
       va<-which(inn[tr$study]==k);tt<-tr[-va,];vv<-tr[va,]
       stopifnot(!any(tt$study %in% vv$study))
       pp[va]<-fit_predict(tt,vv,model,grid[h,,drop=FALSE],SEED+fold+k)
      }
      loss[h]<-weighted.mean((tr$g-pp)^2,weights_study(tr))
     }
     if(any(!is.finite(loss)))stop("Nonfinite tuning loss; do not silently omit models.")
     best<-which.min(loss);mode<-"Nested grouped tuning"
    } else {best<-1L;mode<-"Fixed conservative parameters; exploratory; no inner tuning"}
    tuning_rows[[length(tuning_rows)+1]]<-data.frame(endpoint=ep,model=model,outer_fold=fold,
      grid_id=seq_len(nrow(grid)),parameters=apply(grid,1,function(x)paste(names(grid),x,sep="=",collapse=";")),
      inner_study_balanced_MSE=loss,selected=seq_len(nrow(grid))==best,mode=mode)
    pp<-fit_predict(tr,te,model,grid[best,,drop=FALSE],SEED+fold)
    stopifnot(length(pp)==nrow(te),all(is.finite(pp)))
    prediction_rows[[length(prediction_rows)+1]]<-add(model,pp,encode(tr,te)$novel)
   }
  }
 }
 pred<-bind_rows(prediction_rows);tuning<-bind_rows(tuning_rows)
 folds<-bind_rows(fold_rows);status<-bind_rows(status_rows)
 saveRDS(list(signature=input_signature,pred=pred,tuning=tuning,folds=folds,status=status),cache)
} else {
 cch<-readRDS(cache)
 if(!identical(input_signature,cch$signature))stop("Cache/input specification mismatch; rerun models.")
 pred<-cch$pred;tuning<-cch$tuning;folds<-cch$folds;status<-cch$status
}
write_csv(pred,"S6_observation_level_heldout_predictions.csv")
write_csv(tuning,"05_inner_tuning.csv");write_csv(folds,"06_outer_folds.csv")
write_csv(status,"07_model_omissions.csv")
# Predictive R2 uses SSE/SST, not squared correlation. Negative values are retained.
metrics<-function(z,balanced) {
 w<-if(balanced)weights_study(z)else rep(1,nrow(z));mu<-weighted.mean(z$observed,w)
 mse<-weighted.mean(z$residual^2,w);bmse<-weighted.mean((z$observed-z$baseline)^2,w)
 den<-weighted.mean((z$observed-mu)^2,w)
 data.frame(weighting=if(balanced)"Equal publication"else"Equal observation",n=nrow(z),studies=n_distinct(z$study),
  RMSE=sqrt(mse),MAE=weighted.mean(abs(z$residual),w),predictive_R2=if(den>0)1-mse/den else NA_real_,
  baseline_RMSE=sqrt(bmse),skill_vs_training_mean=if(bmse>0)1-mse/bmse else NA_real_)
}
met<-pred %>% group_by(endpoint,model) %>% group_modify(~bind_rows(metrics(.x,FALSE),metrics(.x,TRUE))) %>% ungroup()
write_csv(met,"S6_performance_vs_baseline.csv")
foldmet<-pred %>% group_by(endpoint,model,outer_fold) %>% group_modify(~bind_rows(metrics(.x,FALSE),metrics(.x,TRUE))) %>% ungroup()
write_csv(foldmet,"08_fold_performance.csv")
cols<-c("Elastic Net"="#B34E32","Random Forest"="#268E9E","XGBoost"="#194E56")
pdat<-pred[pred$model %in% names(cols),];pdat$model<-factor(pdat$model,levels=names(cols))
FONT_SCALE <- 1.35
font_size <- function(size) size * FONT_SCALE

theme_set(
  theme_classic(base_size = font_size(7), base_family = "Arial") +
    theme(
      axis.line = element_line(linewidth = 0.3),
      axis.ticks = element_line(linewidth = 0.3),
      
      plot.title = element_text(size = font_size(7.5), colour = "black", hjust = 0),
      plot.tag = element_text(size = font_size(9), colour = "black", face = "bold"),
      
      axis.title = element_text(size = font_size(5.5), colour = "black"),
      axis.text.x = element_text(size = font_size(5.6), colour = "black"),
      axis.text.y = element_text(size = font_size(6.5), colour = "black", family = "mono"),
      
      legend.position = "top",
      legend.title = element_blank(),
      legend.text = element_text(size = font_size(9), colour = "black"),
      
      plot.margin = margin(4, 5, 4, 5)
    )
)
make_panel<-function(ep,residual=FALSE,index=1L) {
 z<-pdat[pdat$endpoint==ep,];nn<-counts[counts$endpoint==ep,]
 label <- switch(
   ep,
   N2_flux_method_unverified = "N\u2082-labelled flux*",
   NH4_flux          = "NH\u2084\u207A flux",
   NH4_concentration = "NH\u2084\u207A concentration",
   PO4_flux          = "Phosphate flux",
   NO3_flux          = "NO\u2083\u207B flux",
   NO2_flux          = "NO\u2082\u207B flux",
   NOx_flux          = "NO\u2093 flux",
   O2_flux           = "O\u2082 flux",
   CH4_flux          = "CH\u2084 flux",
   N2O_flux          = "N\u2082O flux",
   CO2_flux          = "CO\u2082 flux"
 )
 title<-paste0(label,"\n(n = ",nn$n_retained,"; ",nn$studies," publications)")
 if(!nrow(z)) return(ggplot()+annotate("text",x=0,y=0,label="Not fitted: <3 publications",size=2.3)+
   labs(title=title,x="",y="")+theme(axis.text=element_blank(),axis.ticks=element_blank()))
 if(residual) {
  p<-ggplot(z,aes(predicted,residual,color=model))+geom_hline(yintercept=0,linetype="dashed",linewidth=0.3)
  p<-p+labs(x="Predicted g",y="Residual (observed - predicted)")
 } else {
  lim<-range(c(z$observed,z$predicted),finite=TRUE);pad<-max(diff(lim)*0.04,0.1);lim<-lim+c(-pad,pad)
  p<-ggplot(z,aes(observed,predicted,color=model))+
   annotate("segment",x=lim[1],y=lim[1],xend=lim[2],yend=lim[2],linetype="dashed",linewidth=0.3)+
   coord_cartesian(xlim=lim,ylim=lim)+labs(x="Observed Hedges' g",y="Predicted g")
 } 
 p<-p+geom_point(size=1.1,alpha=0.45,stroke=0)+scale_y_continuous(labels=function(x)sprintf("%7.1f",x))+
  scale_color_manual(values=cols,drop=FALSE)+
  guides(color=guide_legend(override.aes=list(size=1.8,alpha=1)))+labs(title=title)
 if(residual || index!=1L)p<-p+guides(color="none")
 p<-p+labs(tag=if(index==1L)if(residual)"B"else"A" else " ")
 p
}
# Two 4 x 3 grids, blank twelfth cells; every declared endpoint retains its slot.
plots<-c(lapply(seq_along(ENDPOINTS),function(i)make_panel(ENDPOINTS[i],FALSE,i)),list(plot_spacer()),
         lapply(seq_along(ENDPOINTS),function(i)make_panel(ENDPOINTS[i],TRUE,i)),list(plot_spacer()))
# Identical numeric x/y limits in a; equal physical panel rectangles across grid.
# 最上面一行 A 专门放图例，下面六行保持原来的子图顺序
layout_design <- "
AAAA
BCDE
FGHI
JKLM
NOPQ
RSTU
VWXY
"

# 第一个对象是图例区域，其后为原来的24个子图/空白格
plot_list <- c(list(patchwork::guide_area()), plots)
names(plot_list) <- LETTERS[1:25]

fig <- patchwork::wrap_plots(
  plot_list,
  design = layout_design,
  guides = "collect",
  heights = c(0.22, rep(1, 6))
) +
  patchwork::plot_annotation(
    caption = paste(
      "Exploratory raw extraction; source eligibility, SD/SE and direction",
      "require adjudication. * N2 method unverified. n = effect-size records."
    ),
    theme = theme(
      plot.caption = element_text(size = 6, hjust = 0)
    )
  ) &
  theme(
    legend.position = "top",
    legend.direction = "horizontal",
    legend.justification = "center"
  )
source(file.path(SCRIPT_DIR,"measure_panels.R"),encoding="UTF-8")
stem<-file.path(OUT,"Figure_S6_exploratory")
panel_ids<-paste0("panel",seq_len(22))
row_groups<-unname(split(panel_ids,rep(1:6,c(4,4,3,4,4,3))))
column_groups<-unname(split(panel_ids,rep(rep(1:4,length.out=11),2)))
# Column 4 has a deliberate blank cell after each two-panel block.
# Compare contiguous occupied cells, rather than treating the blank as a gutter.
column_groups<-c(column_groups[1:3],list(c("panel4","panel8"),c("panel15","panel19")))
require_patchwork_panel_alignment(fig,paste0(stem,".alignment-layout.json"),paste0(stem,".alignment.json"),
 width_in=WIDTH_MM/25.4,height_in=HEIGHT_MM/25.4,audit_script=file.path(SCRIPT_DIR,"audit_panel_alignment.py"),
 python=Sys.which("python"),panel_ids=panel_ids,row_groups=row_groups,column_groups=column_groups,strict=TRUE)
ggsave(paste0(stem,".pdf"),fig,width=WIDTH_MM,height=HEIGHT_MM,units="mm",device=cairo_pdf,family="Arial")
ggsave(paste0(stem,".png"),fig,width=WIDTH_MM,height=HEIGHT_MM,units="mm",dpi=DPI,device=ragg::agg_png,bg="white")
ggsave(paste0(stem,".tiff"),fig,width=WIDTH_MM,height=HEIGHT_MM,units="mm",dpi=DPI,device=ragg::agg_tiff,compression="lzw",bg="white")
writeLines(capture.output(sessionInfo()),file.path(OUT,"sessionInfo.txt"))
jsonlite::write_json(input_signature,file.path(OUT,"input_manifest.json"),pretty=TRUE,auto_unbox=TRUE)
message("Completed: ",OUT)
