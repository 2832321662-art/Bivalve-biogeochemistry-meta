# ============================================================
# S7 修订完整版：从原始Excel到模拟、统计表及PNG/TIFF/PDF（单R文件）
# 在RStudio中以UTF-8打开，运行全部代码。无需旧版脚本或CSV。
# 用户已确认：sd.c/sd.e为SD；n.c/n.e为独立实验重复数。
# a：全部可计算记录；b：NH4通量，零均值/拟合均值各200轮。
# 不同指标不合并校准。题名聚类为暂定，映射表自动导出。
# 原始Excel和原有图均不覆盖。第一次运行需要完成400轮模拟。
# 同样输入和参数再次运行时自动复用经校验的缓存。
# 方法参考：Pustejovsky, J. E., Rodgers, M. A., (2019).
# Testing for funnel plot asymmetry of standardized mean differences.
# Research Synthesis Methods, 10(1), 57-71. doi:10.1002/jrsm.1332
# ============================================================
try(Sys.setlocale('LC_CTYPE','Chinese (Simplified)_China.utf8'),silent=TRUE)
ROOT <- 'D:/2026/AA综述数据挖掘'
INPUT <- file.path(ROOT,'New-Stata extraction-20261027.xlsx')
OUT <- file.path(ROOT,'outputs','figureS7_R_20261102','single_file_results')
ENDPOINT <- 'NH4_flux' # 与已提供图注一致；当前完整图固定展示NH4通量模拟。
B <- as.integer(Sys.getenv('S7_B','200')) # 正式精度分析可改为2000。
SEED <- 20261103L
USE_CACHE <- TRUE
if (!is.finite(B) || B < 2L) stop('B必须为至少2的整数')
if (!identical(ENDPOINT,'NH4_flux')) stop('当前图注固定为NH4_flux；修改指标时需同步图注')
packages <- c('readxl','stringi','metafor','clubSandwich','ggplot2','patchwork','ragg','jsonlite')
missing <- packages[!vapply(packages,requireNamespace,logical(1),quietly=TRUE)]
if(length(missing)) stop('请先安装缺失包：install.packages(c(',
                        paste(sprintf('"%s"',missing),collapse=','),'))')
suppressPackageStartupMessages({library(ggplot2);library(patchwork)})
dir.create(OUT,recursive=TRUE,showWarnings=FALSE)
if(!file.exists(INPUT)) stop('找不到原始Excel：',INPUT)

# ==================== 指标映射 ====================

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


# ==================== 数据与模型 ====================
num <- function(x) {
  s <- stringi::stri_trans_nfkc(trimws(as.character(x)))
  s <- gsub('\u2212','-',s,fixed=TRUE)
  thousands <- grepl('^[+-]?[0-9]{1,3}(,[0-9]{3})+(\\.[0-9]+)?$',s)
  s[thousands] <- gsub(',','',s[thousands],fixed=TRUE)
  suppressWarnings(as.numeric(s))
}
d <- as.data.frame(readxl::read_excel(INPUT,sheet='Merge'))
d$excel_row <- seq_len(nrow(d))+1L
for(nm in c('n.c','m.c','sd.c','n.e','m.e','sd.e')) d[[nm]]<-num(d[[nm]])
d$endpoint<-unname(endpoint_map[d[['Measurement index']]])
if(anyNA(d$endpoint)) stop('Unmapped endpoint; inspect the mapping.')
complete <- apply(is.finite(as.matrix(d[c('n.c','m.c','sd.c','n.e','m.e','sd.e')])),1,all)
valid <- complete & with(d,n.c>1 & n.e>1 & n.c==floor(n.c) & n.e==floor(n.e) &
                        sd.c>=0 & sd.e>=0 & sd.c+sd.e>0)
valid[is.na(valid)]<-FALSE
write.csv(d[!valid,],file.path(OUT,'invalid_summary_rows.csv'),row.names=FALSE,fileEncoding='UTF-8')
d <- d[valid,]
# Merge identical normalized titles provisionally; export the mapping for review.
# This does not establish 45 verified unique publications: different spellings,
# errata, related papers and remaining aliases still require bibliographic audit.
key <- gsub('[^a-z0-9]','',tolower(stringi::stri_trans_general(d$Study,'Latin-ASCII')))
if(anyNA(key)||any(!nzchar(key))) stop('Missing publication title')
d$publication_cluster<-sprintf('TITLE%03d',match(key,unique(key)))
write.csv(unique(d[c('Publication ID','Study','publication_cluster')]),
          file.path(OUT,'publication_title_mapping.csv'),row.names=FALSE,fileEncoding='UTF-8')
z<-metafor::escalc(measure='SMD',m1i=d[['m.e']],sd1i=d[['sd.e']],n1i=d[['n.e']],
                   m2i=d[['m.c']],sd2i=d[['sd.c']],n2i=d[['n.c']],vtype='LS',correct=TRUE)
d$g<-z$yi;d$vi<-z$vi;d$se<-sqrt(d$vi)
d$q<-sqrt(1/d[['n.c']]+1/d[['n.e']])
counts<-do.call(rbind,lapply(split(d,d$endpoint),function(x)data.frame(
  endpoint=x$endpoint[1],k=nrow(x),title_clusters=length(unique(x$publication_cluster)),
  distinct_q=length(unique(x$q)))))
write.csv(counts,file.path(OUT,'endpoint_feasibility.csv'),row.names=FALSE)
d_all <- d
dd<-d[d$endpoint==ENDPOINT,]
dd$pub<-factor(dd$publication_cluster);dd$effect<-factor(seq_len(nrow(dd)))
if(nlevels(dd$pub)<10) stop('Fewer than 10 title clusters: do not force an asymmetry test.')
if(length(unique(dd$q))<2) stop('Sample-size predictor is constant; slope is unidentifiable.')
write.csv(dd,file.path(OUT,'selected_endpoint_data.csv'),row.names=FALSE,fileEncoding='UTF-8')


cal<-metafor::rma.mv(g,V=vi,random=~1|pub/effect,data=dd,method='REML',sparse=TRUE)
mu_hat<-as.numeric(coef(cal)[1]); tau<-sqrt(cal$sigma2)
calibration<-data.frame(endpoint=ENDPOINT,k=nrow(dd),title_clusters=nlevels(dd$pub),
                       mu=mu_hat,tau_study=tau[1],tau_comparison=tau[2])
write.csv(calibration,file.path(OUT,'calibration.csv'),row.names=FALSE)
print(calibration)
# Plug-in estimates from observed, possibly selected data do not recover the
# unknown unbiased population. Treat this as conditional sensitivity analysis.
# Zero-mean and fitted-mean scenarios share heterogeneity and paired random draws.
scenarios<-data.frame(scenario=c('zero_mean','fitted_mean'),mu=c(0,mu_hat))
fit_test<-function(x,predictor) {
  x$predictor<-x[[predictor]]
  f<-metafor::rma.mv(g,V=vi,mods=~predictor,random=~1|pub/effect,data=x,
                    method='REML',test='z',sparse=TRUE)
  cr<-clubSandwich::coef_test(f,vcov='CR2',cluster=x$pub,coefs=2,test='Satterthwaite')
  c(p_conventional=as.numeric(f$pval[2]),p_CR2=cr$p_Satt[1],df_CR2=cr$df_Satt[1])
}
observed<-do.call(rbind,lapply(c('se','q'),function(pred) {
  a<-fit_test(dd,pred)
  data.frame(predictor=pred,p_conventional=a[1],p_CR2=a[2],df_CR2=a[3])
}))
write.csv(observed,file.path(OUT,'observed_tests_exploratory.csv'),row.names=FALSE)
nt<-dd[['n.e']];nc<-dd[['n.c']];df<-nt+nc-2;K<-nrow(dd);M<-nlevels(dd$pub)
J<-exp(lgamma(df/2)-.5*log(df/2)-lgamma((df-1)/2))
set.seed(SEED); seeds<-sample.int(.Machine$integer.max,B)

# ==================== 可复核模拟缓存 ====================
cache_key <- list(engine='S7-revised-NH4-v1',input_md5=unname(tools::md5sum(INPUT)),
  B=B,seed=SEED,calibration=calibration,nt=nt,nc=nc,pub=as.character(dd$pub),
  seeds=seeds,RNGkind=RNGkind(),
  versions=vapply(c('metafor','clubSandwich'),function(p)as.character(packageVersion(p)),character(1)))
validate_simulation_table <- function(res) {
  if(!is.data.frame(res) || nrow(res)!=nrow(scenarios)*B*2L) return(FALSE)
  needed<-c('scenario','mu','iteration','seed','predictor','p_conventional','p_CR2','df_CR2','warning','error')
  if(!all(needed %in% names(res))) return(FALSE)
  key<-paste(res$scenario,res$iteration,res$predictor,sep=':')
  expected<-expand.grid(scenario=scenarios$scenario,iteration=seq_len(B),predictor=c('se','q'))
  if(anyDuplicated(key) || !setequal(key,paste(expected$scenario,expected$iteration,expected$predictor,sep=':'))) return(FALSE)
  if(anyNA(res$seed) || any(res$seed != seeds[res$iteration])) return(FALSE)
  targets<-scenarios$mu[match(res$scenario,scenarios$scenario)]
  if(anyNA(res$mu) || any(abs(res$mu-targets)>1e-10)) return(FALSE)
  TRUE
}
cache_file <- file.path(OUT,'simulation_cache.rds')
reuse <- FALSE
if(USE_CACHE && file.exists(cache_file)) {
  cached<-readRDS(cache_file)
  reuse<-identical(cached$key,cache_key) && validate_simulation_table(cached$results)
  if(reuse) {res<-cached$results;cat('复用已校验的模拟缓存\n')}
}
if(!reuse) {

rows<-vector('list',nrow(scenarios)*B*2L);idx<-0L
for(s in seq_len(nrow(scenarios))) for(b in seq_len(B)) {
  set.seed(seeds[b])
  theta<-scenarios$mu[s]+rnorm(M,0,tau[1])[as.integer(dd$pub)]+rnorm(K,0,tau[2])
  delta<-theta+sqrt(1/nt+1/nc)*rnorm(K)
  x<-dd;x$g<-J*delta/sqrt(rchisq(K,df)/df)
  x$vi<-1/nt+1/nc+x$g^2/(2*(nt+nc));x$se<-sqrt(x$vi)
  for(pred in c('se','q')) {
    idx<-idx+1L; warn<-character();error<-''
    ans<-tryCatch(withCallingHandlers(fit_test(x,pred),warning=function(w) {
      warn<<-c(warn,conditionMessage(w));invokeRestart('muffleWarning')
    }),error=function(e){error<<-conditionMessage(e);rep(NA_real_,3)})
    rows[[idx]]<-data.frame(scenario=scenarios$scenario[s],mu=scenarios$mu[s],
      iteration=b,seed=seeds[b],predictor=pred,p_conventional=ans[1],p_CR2=ans[2],
      df_CR2=ans[3],warning=paste(unique(warn),collapse=' | '),error=error)
  }
  if(b%%20==0) cat(scenarios$scenario[s],b,'/',B,'\n')
}
res<-do.call(rbind,rows)
write.csv(res,file.path(OUT,'simulation_results.csv'),row.names=FALSE)


  if(!validate_simulation_table(res)) stop('模拟行数、场景、种子或均值验证失败')
  saveRDS(list(key=cache_key,results=res),cache_file)
}
write.csv(res,file.path(OUT,'simulation_results.csv'),row.names=FALSE)

summary<-do.call(rbind,lapply(split(res,interaction(res$scenario,res$predictor)),function(a) {
  do.call(rbind,lapply(c('p_conventional','p_CR2'),function(method) {
    p<-a[[method]];p<-p[is.finite(p)];n<-length(p);k<-sum(p<.05)
    if(!n) return(data.frame(scenario=a$scenario[1],predictor=a$predictor[1],method=method,
                            attempted=B,successful=0,rejected=NA,rate=NA,lo=NA,hi=NA))
    ci<-binom.test(k,n)$conf.int
    data.frame(scenario=a$scenario[1],predictor=a$predictor[1],method=method,
      attempted=B,successful=n,rejected=k,rate=k/n,lo=ci[1],hi=ci[2])
  }))
}))
write.csv(summary,file.path(OUT,'rejection_summary.csv'),row.names=FALSE);print(summary)
writeLines(capture.output(sessionInfo()),file.path(OUT,'sessionInfo.txt'))
if(any(summary$successful<.95*B)) stop('Failure rate >5%; inspect logs before interpreting.')


# ==================== a：全部真实数据 ====================
sim_summary <- summary
d <- d_all
d$triplicate <- d[['n.c']]==3 & d[['n.e']]==3
d$replication <- factor(ifelse(d$triplicate,'n = 3 in both groups','Other sample sizes'),
                        levels=c('n = 3 in both groups','Other sample sizes'))
d$se_formula <- sqrt(1/d[['n.e']]+1/d[['n.c']]+d$g^2/(2*(d[['n.e']]+d[['n.c']])))
stopifnot(max(abs(d$se-d$se_formula))<1e-8)
stats <- data.frame(input_rows=nrow(d)+sum(!valid),included=nrow(d),excluded=sum(!valid),
  triplicate=sum(d$triplicate),r_se_abs_g=cor(d$se,abs(d$g)))
write.csv(stats,file.path(OUT,'data_audit.csv'),row.names=FALSE)
write.csv(d,file.path(OUT,'panel_a_source_data.csv'),row.names=FALSE,fileEncoding='UTF-8')
K <- nrow(d)

# 3. Figure. Blue = triplicate; red = other n. These are not habitat classes.
cols <- c('n = 3 in both groups'='#4C78A8','Other sample sizes'='#D46A63')
counts <- table(d$replication)
labs <- paste0(names(counts),' (k = ',as.integer(counts),')')
base <- theme_classic(base_size=9,base_family='Helvetica')+
  theme(axis.line=element_line(linewidth=.35),axis.ticks=element_line(linewidth=.35),
        plot.margin=margin(5,7,5,5),plot.tag=element_text(face='bold',size=12),
        legend.position='top',legend.title=element_blank(),legend.text=element_text(size=7))
theme_set(base)
curve_data <- data.frame(g=seq(min(c(d$g,-10)),max(c(d$g,10)),length.out=3000))
curve_data$se <- sqrt(2/3+curve_data$g^2/12)
scatter <- function(dat,curve_dat=curve_data) ggplot(dat,aes(g,se))+
  geom_line(data=curve_dat,aes(g,se),inherit.aes=FALSE,colour='#404040',linewidth=.45)+
  geom_point(aes(colour=replication),size=.9,alpha=.65)+
  scale_colour_manual(values=cols,breaks=names(counts),labels=labs,drop=FALSE)+
  labs(x="Hedges' g",y='Standard error of g')
pa <- scatter(d)+labs(tag='a')+
  annotate('text',x=Inf,y=Inf,hjust=1.05,vjust=1.4,size=2.65,
           label=sprintf('k = %d; r(SE, |g|) = %.3f',K,stats$r_se_abs_g))
# Zoom is a coordinate view: observations are not removed from the main panel.
pin <- scatter(d[abs(d$g)<=10 & d$se<=3.5,],
               curve_data[abs(curve_data$g)<=10,])+
  coord_cartesian(xlim=c(-10,10),ylim=c(0,3.5))+
  scale_x_continuous(breaks=c(-10,0,10))+scale_y_continuous(breaks=c(1,2,3))+
  labs(x=NULL,y=NULL,title='|g| <= 10')+
  theme(legend.position='none',plot.title=element_text(size=7),
        axis.text=element_text(size=7),plot.background=element_rect(fill='white',colour=NA),
        plot.margin=margin(3,3,3,3))
pa <- pa+inset_element(pin,left=.55,bottom=.48,right=.96,top=.86,align_to='panel')

x <- sim_summary
cal <- calibration

x<-x[(x$predictor=='se') | (x$predictor=='q' & x$method=='p_CR2'),]
x$test<-ifelse(x$predictor=='q','n-based\nCR2',
               ifelse(x$method=='p_CR2','SE\nCR2','SE\nWald'))
x$test<-factor(x$test,levels=c('SE\nWald','SE\nCR2','n-based\nCR2'))
x$scenario<-factor(x$scenario,levels=c('zero_mean','fitted_mean'),
                   labels=c('Zero mean',sprintf('Fitted mean (%.2f)',cal$mu)))
pb<-ggplot(x,aes(test,rate,fill=test))+
  geom_col(width=.65)+geom_errorbar(aes(ymin=lo,ymax=hi),width=.15,linewidth=.35)+
  geom_text(aes(y=hi,label=sprintf('%.1f%%',rate*100)),vjust=-.6,size=2.6)+
  geom_hline(yintercept=.05,linetype=2,linewidth=.35)+
  facet_wrap(~scenario,nrow=1)+
  scale_fill_manual(values=c('#83837D','#268391','#B68142'),guide='none')+
  scale_y_continuous(limits=c(0,1.1),breaks=seq(0,1,.2),expand=expansion(mult=c(0,0)))+
  labs(x=NULL,y='Slope-test rejection rate',tag='b')+
  theme(legend.position='none',strip.background=element_blank(),
        strip.text=element_text(size=8),axis.text.x=element_text(size=7))
caption<-sprintf('a: All %d computable extraction comparisons; gray curve: n = 3 per group. b: NH4 flux only, k = %d; %d provisional title clusters.\nNo-selection simulations: %d per scenario; study/comparison SD = %.2f/%.2f. n-based predictor = sqrt(1/n.e + 1/n.c).\nError bars: exact 95%% binomial intervals; dashed line: 5%%. Conditional model sensitivity; actual shared-control/time covariance is not reconstructed.',K,cal$k,cal$title_clusters,unique(x$attempted),cal$tau_study,cal$tau_comparison)
fig<-(pa+pb)+plot_layout(widths=c(2.2,1.8),guides='keep')+
  plot_annotation(caption=caption,theme=theme(plot.caption=element_text(size=7,hjust=0),
                                            plot.margin=margin(5,5,5,5)))
W<-10;H<-4.4;DPI<-600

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
  rows <- grob$layout[grepl("^panel(?:-[0-9]+)?$|^panel;", grob$layout$name, perl = TRUE), , drop = FALSE]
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
  grDevices::pdf(probe_path, width = width_in, height = height_in, family = 'Helvetica',useDingbats=FALSE)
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

  grid::pushViewport(grid::viewport(layout = grid::grid.layout(
    nrow=length(grob$heights), ncol=length(grob$widths),
    widths=grob$widths, heights=grob$heights, respect=grob$respect)))
  panels <- lapply(seq_len(nrow(panel_rows)), function(index) {
    row <- panel_rows[index, ]
    grid::pushViewport(grid::viewport(layout.pos.row=c(row$t,row$b),layout.pos.col=c(row$l,row$r)))
    lower <- grid::deviceLoc(grid::unit(0,'npc'),grid::unit(0,'npc'),valueOnly=TRUE)
    upper <- grid::deviceLoc(grid::unit(1,'npc'),grid::unit(1,'npc'),valueOnly=TRUE)
    grid::popViewport()
    left <- lower$x*72; right <- upper$x*72
    bottom <- lower$y*72; top <- upper$y*72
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



# ==================== R原生渲染几何检查 ====================
# 量取最终设备上的真实绘图区；不要求用户安装Python。
require_patchwork_panel_alignment <- function(plot,manifest_path,report_path,width_in,height_in) {
  m <- write_patchwork_panel_layout(plot,manifest_path,width_in,height_in,
    exemptions=list(list(panels=c('a','b'),checks='panel-width',
                          reason='Intentional asymmetric scatter and simulation layout')))
  boxes<-do.call(rbind,lapply(m$panels,function(p)p$bbox_pt))
  if(nrow(boxes)!=2 || any(!is.finite(boxes)) || any(boxes[,3]<=boxes[,1]) || any(boxes[,4]<=boxes[,2])) stop('布局无法量取')
  deviation<-max(diff(range(boxes[,2])),diff(range(boxes[,4])))
  report<-list(verdict=if(deviation<=1.5)'PASS' else 'FAIL',
               maximum_shared_edge_deviation_pt=deviation,tolerance_pt=1.5)
  jsonlite::write_json(report,report_path,pretty=TRUE,auto_unbox=TRUE)
  if(deviation>1.5) stop('两个主面板的顶部/底部未对齐；请检查排版')
  cat('R布局检查通过\n')
}
require_patchwork_panel_alignment(fig,file.path(OUT,'panel_layout.json'),
                                 file.path(OUT,'panel_alignment_audit.json'),W,H)

for(ext in c('png','tiff','pdf')) {
  filename<-file.path(OUT,paste0('FigureS7_revised.',ext))
  if(ext=='png') ragg::agg_png(filename,width=W,height=H,units='in',res=DPI)
  if(ext=='tiff') ragg::agg_tiff(filename,width=W,height=H,units='in',res=DPI,compression='lzw')
  if(ext=='pdf') grDevices::pdf(filename,width=W,height=H,family='Helvetica',useDingbats=FALSE)
  print(fig);dev.off()
}
cat('Revised figure saved:',OUT,'\n')


# 此版本对应已提供的修订图。模拟条件并不重建共享对照/时间协方差。
# q为回归预测量；工作权重仍使用g的原LS方差。
# 题名归并是暂定聚类，不等于完成文献身份审计。
writeLines(capture.output(sessionInfo()),file.path(OUT,'sessionInfo.txt'))
legend_text <- sprintf("Supplementary Fig. S7 | Effect-size–standard-error coupling and conditional sensitivity of slope tests. a, Hedges’ g and its LS estimated standard error for %d computable comparisons in the supplied extraction workbook. Blue, n = 3 in both groups (%d comparisons); red, other sample sizes. The gray curve is sqrt(2/3 + g^2/12), applicable to n = 3 per group. The inset shows |g| <= 10 and SE <= 3.5. b, No-selection simulations using the NH4-flux sample sizes and grouping (%d comparisons; %d provisional clusters defined by normalized publication titles). Two scenarios used a zero mean or a fitted mean of %.4f; both used fitted study-level and comparison-level standard deviations of %.4f and %.4f. Each scenario comprised %d generated datasets. Three-level REML slope tests used estimated SE or q = sqrt(1/n.e + 1/n.c) as the predictor, with conventional normal Wald or publication-clustered CR2/Satterthwaite inference. The original LS variance remained the working variance for both predictors. Bars show rejection proportions at P < 0.05; error bars show exact 95%% binomial intervals; the dashed line denotes 5%%. These conditional simulations assumed normal groups and independent sampling errors and did not reconstruct actual shared-control or repeated-measure covariance. Calibration uses plug-in estimates from observed data and does not recover an unbiased population or propagate parameter-estimation uncertainty. Results do not establish the presence or absence of publication bias.\n",nrow(d),sum(d$triplicate),cal$k,cal$title_clusters,cal$mu,cal$tau_study,cal$tau_comparison,B)
writeLines(legend_text,file.path(OUT,'FigureS7_legend_EN.txt'),useBytes=TRUE)
