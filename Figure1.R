# 直接从原始Excel筛选用户指定11指标，绘制Figure 1 A/B/C。
# 运行：在RStudio用UTF-8打开此文件，点击Source。
# 输出：PNG、TIFF、PDF；另外保存实际作图数据CSV供核对。
if(.Platform$OS.type=="windows") suppressWarnings(Sys.setlocale("LC_CTYPE","Chinese_China.utf8"))

# ---------------- 用户参数 ----------------
input_file <- "D:/2026/AA综述数据挖掘/New-Stata extraction-20261027.xlsx"
input_sheet <- "Merge"
output_dir <- "D:/2026/AA综述数据挖掘/outputs/figure1_11indicators_20261029/results/"
width_mm <- 240
dpi <- 600
font <- "Arial"
# title：仅合并规范化后完全相同的文献标题；映射表会同时导出。
# original_id：严格按原表Publication ID计数（不同ID可能属于同一篇文献）。
publication_count_mode <- "title"

packages <- c("readxl","readr","dplyr","tidyr","stringr","stringi","ggplot2","patchwork","ragg","jsonlite")
missing <- packages[!vapply(packages,requireNamespace,logical(1),quietly=TRUE)]
if(length(missing)) stop("缺包，请先运行：install.packages(c(",paste(sprintf('"%s"',missing),collapse=", "),"))")
suppressPackageStartupMessages({library(dplyr);library(tidyr);library(ggplot2);library(patchwork)})
if(!file.exists(input_file)) stop("找不到原始表：",input_file)
dir.create(output_dir,recursive=TRUE,showWarnings=FALSE)
raw <- readxl::read_excel(input_file,sheet=input_sheet,.name_repair="check_unique")
required <- c("Study","Publication ID","Shellfish group","Study type","Measurement index")
if(!all(required %in% names(raw))) stop("缺少字段：",paste(setdiff(required,names(raw)),collapse=", "))
clean <- function(x) {x<-trimws(as.character(x));x[is.na(x)]<-"";x}

# ---------------- 只规范拼写，不替换任何统计值 ----------------
ascii_chemical <- function(s) {
 s<-stringi::stri_trans_nfkc(clean(s))
 s<-stringr::str_replace_all(s,c("μ"="u","µ"="u","−"="-","⁻"="-","ₓ"="x","–"="-","（"="(","）"=")"))
 s
}
indicator_key <- function(s) {
 s<-tolower(ascii_chemical(s));s<-gsub("\\s+","",s)
 s<-gsub("m\\^?2","m2",s);s<-gsub("[()]","",s)
 s
}
original_labels <- unique(clean(raw$`Measurement index`))
dict <- tibble(indicator_original=original_labels,indicator_key=indicator_key(original_labels)) %>%
 group_by(indicator_key) %>% mutate(indicator_display=ascii_chemical(first(indicator_original))) %>% ungroup()
if(any(dict$indicator_original=="")) stop("原表指标名称缺失，请核对。")
title_key <- gsub("[^[:alnum:]]","",tolower(ascii_chemical(raw$Study)))
original_pub <- clean(raw$`Publication ID`)
if(any(original_pub=="")) stop("原表文献ID缺失，请核对。")
if(publication_count_mode=="title") {
 pub_key<-ifelse(title_key=="",paste0("ID_",original_pub),paste0("TITLE_",title_key))
} else if(publication_count_mode=="original_id") pub_key<-paste0("ID_",original_pub) else stop("无效publication_count_mode")
dat <- tibble(source_row=seq_len(nrow(raw))+1L,comparison_id=sprintf("RAW%04d",seq_len(nrow(raw))),
 publication_id=paste0("REF",sprintf("%03d",match(pub_key,sort(unique(pub_key))))),
 publication_id_original=original_pub,study_title=clean(raw$Study),indicator_original=clean(raw$`Measurement index`),
 outcome=indicator_key(raw$`Measurement index`),bivalve_group=clean(raw$`Shellfish group`),setting=clean(raw$`Study type`))
if(any(dat$bivalve_group=="")) dat$bivalve_group[dat$bivalve_group==""]<-"Unreported"
if(anyDuplicated(dat$comparison_id)) stop("作图记录ID重复")
# ---------------- 用户指定的11指标；按清单顺序排列 ----------------
# 用面积/时间单位识别遗漏Flux字样的通量，不把浓度并入通量。
# reactive P覆盖原表PO4、SRP、DIP的面积通量标签；不包含磷浓度。
# 这是证据覆盖统计中的响应分类，不执行跨方法效应量合并。
selected_order <- c("NH4_flux","NH4_concentration","PO4_flux","N2_flux","NO3_flux","NO2_flux","NOx_flux", "O2_flux","CH4_flux","N2O_flux","CO2_flux")
selected_labels <- c(
  NH4_flux          = "NH\u2084\u207A flux",
  NH4_concentration = "NH\u2084\u207A concentration",
  PO4_flux          = "Reactive P flux",
  N2_flux           = "N\u2082-labelled flux*",
  NO3_flux          = "NO\u2083\u207B flux",
  NO2_flux          = "NO\u2082\u207B flux",
  NOx_flux          = "NO\u2093 flux",
  O2_flux           = "O\u2082 flux",
  CH4_flux          = "CH\u2084 flux",
  N2O_flux          = "N\u2082O flux",
  CO2_flux          = "CO\u2082 flux"
)
k<-dat$outcome
area_flux<-grepl("umol/m2/h",k,fixed=TRUE)
dat$outcome_original_key<-k
dat$outcome<-case_when(
 grepl("^nh4\\+?",k) & (grepl("flux",k)|area_flux) ~ "NH4_flux",
 grepl("^nh4\\+?",k) & (grepl("umol/l",k,fixed=TRUE)|grepl("um$",k)) ~ "NH4_concentration",
 grepl("^(po4|srp|dip|phosphate)",k) & area_flux ~ "PO4_flux",
 grepl("^n2flux",k) ~ "N2_flux",
 grepl("^no3-?flux",k) ~ "NO3_flux",
 grepl("^no2-?flux",k) ~ "NO2_flux",
 grepl("^noxflux",k) ~ "NOx_flux",
 grepl("^o2",k) & area_flux ~ "O2_flux",
 grepl("^ch4flux",k) ~ "CH4_flux",
 grepl("^n2oflux",k) ~ "N2O_flux",
 grepl("^co2flux",k) ~ "CO2_flux",
 TRUE ~ NA_character_)
all_rows<-dat
readr::write_excel_csv(all_rows %>% filter(is.na(outcome)),file.path(output_dir,"excluded_other_indicators.csv"))
dat<-dat %>% filter(outcome %in% selected_order)
if(!setequal(unique(dat$outcome),selected_order)) stop("指定指标缺失：",paste(setdiff(selected_order,unique(dat$outcome)),collapse=", "))
selected_mapping<-dat %>% count(indicator_original,outcome,name="n_source_rows")
readr::write_excel_csv(selected_mapping,file.path(output_dir,"selected_indicator_mapping.csv"))
readr::write_excel_csv(tibble(source_rows=nrow(raw),selected_rows=nrow(dat),excluded_other_indicator_rows=nrow(raw)-nrow(dat),selected_outcomes=n_distinct(dat$outcome)),file.path(output_dir,"selection_counts.csv"))
publication_map <- dat %>% distinct(publication_id,publication_id_original,study_title)
# 报告文献标题归并的依据；不把同一文献或重复发表当成独立实验研究。
readr::write_excel_csv(publication_map,file.path(output_dir,"publication_mapping.csv"))
readr::write_excel_csv(dict,file.path(output_dir,"indicator_spelling_mapping.csv"))

# 为标签去掉冗长单位；相同短标签仍通过原指标映射表区分。
short_label <- function(x) {
 x<-ascii_chemical(x)
 # Remove unit/descriptive suffixes, but preserve chemical parentheses such as S(OH)4.
 x<-sub("\\s*\\((u?mol|mg|ug|%|mass|organic|Dissolved|Issolved|Soluble).*$","",x,ignore.case=TRUE)
 x<-gsub("\\s+"," ",x)
 x<-ifelse(nchar(x)==0,"Unlabelled",x)
 stringr::str_wrap(x,26)
}
label_map <- tibble(indicator_key=selected_order,indicator_display=unname(selected_labels[selected_order]),label=unname(selected_labels[selected_order]))
# 短标签相同时添加序号，不把不同测量合并。
for(z in unique(label_map$label[duplicated(label_map$label)])) {
 ii<-which(label_map$label==z);label_map$label[ii]<-paste0(z," [",seq_along(ii),"]")
}
readr::write_excel_csv(label_map,file.path(output_dir,"plot_label_mapping.csv"))
counts <- dat %>% group_by(outcome) %>% summarise(q=n_distinct(comparison_id),n_pub=n_distinct(publication_id),.groups="drop") %>%
 left_join(label_map,by=c("outcome"="indicator_key")) %>% arrange(desc(q),outcome)
# B/C采用用户给出的11指标顺序；不按数量或结果大小重排。
ordering <- selected_order
dat$outcome<-factor(dat$outcome,levels=rev(ordering));counts$outcome<-factor(counts$outcome,levels=rev(ordering))
taxa<-c("Oyster","Mussels","Clam","Scallop",sort(setdiff(unique(dat$bivalve_group),c("Oyster","Mussels","Clam","Scallop"))))
coverage <- dat %>% group_by(outcome,bivalve_group) %>% summarise(n_pub=n_distinct(publication_id),.groups="drop") %>%
 complete(outcome,bivalve_group=taxa,fill=list(n_pub=0L)) %>% mutate(bivalve_group=factor(bivalve_group,levels=taxa))
stopifnot(sum(counts$q)==nrow(dat),nrow(dat)+sum(is.na(all_rows$outcome))==nrow(raw),nrow(counts)==11)
readr::write_excel_csv(dat,file.path(output_dir,"source_rows_used.csv"))
readr::write_excel_csv(counts,file.path(output_dir,"panel_B_counts.csv"))
readr::write_excel_csv(coverage,file.path(output_dir,"panel_C_coverage.csv"))

# ---------------- A：分析框架，纯文字路线图 ----------------
theme_set(theme_classic(base_size=8,base_family=font))
cards<-tibble(x=c(.03,1.05,2.07),xend=c(.93,1.95,2.97),
 title=c("Biogeochemical responses","Robustness of inference","Scope of inference"),
 question=c("How do biogeochemical outcomes\ndiffer between reported conditions?","How sensitive are conclusions\nto dependence and analysis choices?","Which bivalve groups and settings\nare represented by the evidence?"),
 method=c("Outcome-specific synthesis\nand uncertainty assessment","Sensitivity analyses\nand publication-level inference","Evidence abundance\nand taxonomic coverage"))
panel_a <- ggplot() +
  geom_rect(
    data = cards,
    aes(xmin = x, xmax = xend, ymin = .04, ymax = .96),
    fill = "#EAF2FA",       # 淡蓝色背景
    colour = "#5381B1",     # 与图2一致的蓝色边框
    linewidth = .4
  ) +
 geom_text(data=cards,aes(x=(x+xend)/2,y=.81,label=title),fontface="bold",size=3.5,family=font,colour="#294F5A")+
 geom_text(data=cards,aes(x=(x+xend)/2,y=.55,label=question),size=3.1,family=font,lineheight=1.1)+
 geom_segment(data=cards,aes(x=x+.06,xend=xend-.06,y=.35,yend=.35),colour="#A2B9BC",linewidth=.3)+
 geom_text(data=cards,aes(x=(x+xend)/2,y=.2,label=method),size=3.1,family=font,lineheight=1.1)+
 annotate("segment",x=c(.95,1.97),xend=c(1.03,2.05),y=.5,yend=.5,colour="#527A83",linewidth=.4,
  arrow=grid::arrow(length=grid::unit(1.3,"mm")))+
 coord_cartesian(xlim=c(0,3),ylim=c(0,1),expand=FALSE)+theme_void(base_family=font)+
 labs(title="A   Analytical framework")+theme(plot.title=element_text(size=10,face="bold"),plot.margin=margin(5,7,5,7))

# ---------------- B：比较数与文献数；C：类群覆盖 ----------------
style<-theme(plot.title=element_text(size=10,face="bold",margin=margin(b=6)),plot.subtitle = element_text(
  size = 10,
  colour = "black",
  margin = margin(b = 8)
),
axis.text = element_text(size = 8, colour = "black"),
axis.text.y = element_text(size = 10, colour = "black"),axis.title=element_text(size=8),axis.ticks.y=element_blank(),axis.line.y=element_blank(),plot.margin=margin(5,8,5,8))
yscale<-function(show=TRUE) scale_y_discrete(limits=rev(ordering),drop=FALSE,
 labels=if(show) function(x) label_map$label[match(x,label_map$indicator_key)] else function(x) rep("",length(x)),expand=expansion(add=.65))
bar<-function(field,title,subtitle,show,fill) ggplot(counts,aes(x=.data[[field]],y=outcome))+
 geom_col(width=.66,fill=fill)+geom_text(aes(label=.data[[field]]),hjust=-.25,size=2.7,family=font)+yscale(show)+
 scale_x_continuous(limits=c(0,max(counts[[field]])*1.22+1),expand=expansion(mult=0),breaks=scales::breaks_pretty(3))+
 labs(title=title,subtitle=subtitle,x="Count",y=NULL)+style
panel_q <- bar(
  "q", "B   Evidence abundance",
  "Original comparisons, q",
  TRUE, "#F1c8c4"
)

panel_n <- bar(
  "n_pub", " ",
  "Contributing publications, n",
  FALSE, "#5381B1"
)
panel_c<-ggplot(coverage,aes(x=bivalve_group,y=outcome))+geom_tile(aes(fill=n_pub),width=.95,height=.86,colour="white",linewidth=.4)+
 geom_text(aes(label=ifelse(n_pub==0,"-",as.character(n_pub)),colour=n_pub>max(n_pub)*.55),size=2.8,family=font)+
  scale_fill_gradientn(
    colours = c(
      "#FBFAFE",  # 数量少：浅珊瑚色
      "#F1c8c4",  # 中间：近白色
      "#5381B1"   # 数量多：蓝色
    ),
    guide = "none"
  ) +
  scale_colour_manual(
    values = c(
      "FALSE" = "#111111",
      "TRUE"  = "#111111"
    ),
    guide = "none"
  ) +
 yscale(FALSE)+scale_x_discrete(drop=FALSE,expand=expansion(add=.5))+labs(title="C   Taxonomic coverage",subtitle="Publications in each outcome-by-taxon cell",x=NULL,y=NULL)+
 style+theme(axis.line=element_blank(),axis.ticks=element_blank())
height_mm<-max(190,95+nrow(counts)*8)
figure<-panel_a+panel_q+panel_n+panel_c+plot_layout(design="AAA\nBCD",widths=c(1,1,1.7),heights=c(44,height_mm-90))+
 plot_annotation(title="Analytical framework and structure of the bivalve evidence inventory",
 subtitle=paste(nrow(dat),"source rows |",n_distinct(dat$publication_id),"publication groups |",nrow(counts),"indicator labels"),
 caption=paste("Only the 11 specified outcomes are shown. q counts extracted rows; n counts publication groups, not independent experiments.",
  "\nPublication grouping:",if(publication_count_mode=="title") "exact normalized titles (mapping exported)." else "original source IDs.",
  "\nA publication may contribute to several cells. '-' means no records in this dataset. Framework arrows do not imply causation."),
 theme=theme(plot.title=element_text(size=12,face="bold",family=font),plot.subtitle=element_text(size=8,family=font),
             plot.caption = element_text(
               size = 10,
               colour = "black",
               hjust = 0,
               lineheight = 1.15,
               family = font
             ),plot.margin=margin(10,10,10,10)))

# ---------------- 实际绘制尺寸检查（仅需R，不依赖Python） ----------------
probe<-tempfile(fileext=".pdf");grDevices::cairo_pdf(probe,width=width_mm/25.4,height=height_mm/25.4)
g<-patchwork::patchworkGrob(figure)
grid::grid.newpage();grid::grid.draw(g);grid::grid.force()
rr<-g$layout[grepl("^panel-[0-9]+$",g$layout$name),,drop=FALSE]
ids<-c("A","B_records","B_publications","C")
stopifnot(nrow(rr)==4)
vps<-grid::grid.ls(viewports=TRUE,grobs=FALSE,print=FALSE)$name
rects<-lapply(seq_len(nrow(rr)),function(i){
 r<-rr[i,];v<-vps[startsWith(vps,paste0(r$name,"."))];stopifnot(length(v)==1)
 grid::seekViewport(v);lo<-grid::deviceLoc(grid::unit(0,"npc"),grid::unit(0,"npc"),valueOnly=TRUE)
 hi<-grid::deviceLoc(grid::unit(1,"npc"),grid::unit(1,"npc"),valueOnly=TRUE);grid::upViewport(0)
 list(id=ids[i],bbox_pt=c(lo$x,lo$y,hi$x,hi$y)*72)
})
grDevices::dev.off();unlink(probe)
bottom<-do.call(rbind,lapply(rects[-1],function(x)x$bbox_pt))
stopifnot(diff(range(bottom[,2]))<1.5,diff(range(bottom[,4]))<1.5,
 abs(diff(bottom[1,c(1,3)])-diff(bottom[2,c(1,3)]))<1.5)
jsonlite::write_json(list(figure=list(width_pt=width_mm/25.4*72,height_pt=height_mm/25.4*72),panels=rects,
 row_groups=list(c("B_records","B_publications","C")),exemptions=list(list(panels="C",checks="panel-width",reason="Four-column taxon matrix intentionally wider than one count panel"))),
 file.path(output_dir,"Figure1.alignment-layout.json"),auto_unbox=TRUE,pretty=TRUE)

# ---------------- 仅三种最终图片格式 ----------------
target<-file.path(output_dir,"Figure1_ABC")
ggsave(paste0(target,".pdf"),figure,width=width_mm,height=height_mm,units="mm",device=grDevices::cairo_pdf,bg="white",limitsize=FALSE)
ggsave(paste0(target,".png"),figure,width=width_mm,height=height_mm,units="mm",device=ragg::agg_png,dpi=dpi,bg="white",limitsize=FALSE)
ggsave(paste0(target,".tiff"),figure,width=width_mm,height=height_mm,units="mm",device=ragg::agg_tiff,dpi=dpi,compression="lzw",bg="white",limitsize=FALSE)
ggsave(file.path(output_dir,"Figure1_ABC_preview.png"),figure,width=width_mm,height=height_mm,units="mm",device=ragg::agg_png,dpi=140,bg="white",limitsize=FALSE)
capture.output(sessionInfo(),file=file.path(output_dir,"R_sessionInfo.txt"))
message("完成：原表",nrow(raw),"行；指定11指标保留",nrow(dat),"行；其他指标",nrow(raw)-nrow(dat),"行单列归档。输出目录：",output_dir)
