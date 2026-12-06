# Render Figure 1 and Supplementary Figures S1–S4 using only saved aggregate results.
suppressPackageStartupMessages({library(ggplot2);library(sf);library(ggrepel);library(cowplot)})
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 3L) {
  stop("Usage: Rscript figures/recording_maps.R CORRECTED_RESULTS DHS_BOUNDARY_DIRECTORY OUTPUT_DIRECTORY", call. = FALSE)
}
saved <- normalizePath(args[1], mustWork = TRUE)
boundaries <- normalizePath(args[2], mustWork = TRUE)
target <- args[3]
dir.create(target, recursive = TRUE, showWarnings = FALSE)
if (!dir.exists(target)) stop("Unable to create the figure output directory.")
yrs <- c(2008, 2013, 2018, 2024)
rall<-read.csv(file.path(saved,'recording_prevalence.csv'),na.strings=c('NA',''))
# Retain the original qualification for results generated using 12 variance groups.
support_file <- file.path(saved, "stratum_psu_support.csv")
strata_2008 <- if (file.exists(support_file)) {
  sum(startsWith(as.character(read.csv(support_file)$stratum), "2008:"))
} else NA_integer_
coarse_2008 <- isTRUE(strata_2008 == 12L)
canon<-function(x){x<-tolower(gsub('[^a-zA-Z0-9]','',x));x[grepl('abuja|^fct',x)]<-'fct';x}
names_pretty<-c(akwaibom='Akwa Ibom',crossriver='Cross River',fct='FCT')
load_shape<-function(y){
 zipfile <- list.files(boundaries, paste0('^Nigeria ',y,' DHS.*[.]zip$'), full.names=TRUE, ignore.case=TRUE)
 if (length(zipfile) != 1L) stop('Expected one DHS boundary archive for ', y)
 layers<-unzip(zipfile,list=TRUE)$Name;layers<-layers[grepl('[.]shp$',layers)]
 shp<-do.call(rbind,lapply(layers,function(l)sf::st_read(paste0('/vsizip/',zipfile,'/',l),quiet=TRUE)))
 shp<-shp[shp$REGVAR=='shstate',];shp$id<-canon(shp$REGNAME);shp<-st_transform(st_make_valid(shp),6933)
 stopifnot(nrow(shp)==37L,anyDuplicated(shp$id)==0L);shp[order(shp$id),]
}
shapes<-lapply(yrs,load_shape);bb<-sf::st_bbox(do.call(rbind,shapes))
px<-(bb['xmax']-bb['xmin'])*.10;py<-(bb['ymax']-bb['ymin'])*.04
pal<-c('#f3f8f2','#d5e9d8','#a8d7c6','#70bdaf','#399d9c','#17788a','#075268')
plots<-lapply(seq_along(yrs),function(i){
 y<-yrs[i];s<-shapes[[i]];tab<-rall[rall$year==y,];nat<-tab[tab$state=='national',];r<-tab[match(s$id,tab$state),];stopifnot(all(r$state==s$id))
 s$p<-100*r$estimate;d<-data.frame(x=st_coordinates(st_point_on_surface(st_geometry(s)))[,1],y=st_coordinates(st_point_on_surface(st_geometry(s)))[,2],id=tools::toTitleCase(s$id),value=s$p)
 pretty<-names_pretty[s$id];d$id[!is.na(pretty)]<-pretty[!is.na(pretty)];d$label<-sprintf('%s\n%.1f%%',d$id,d$value)
 p<-ggplot(s)+geom_sf(aes(fill=p),colour='#496b63',linewidth=.24)+
  geom_label_repel(data=d,aes(x=x,y=y,label=label),fontface='bold',size=2.7,lineheight=.94,fill='#fffffff2',colour='#143538',label.size=0,label.padding=grid::unit(.1,'lines'),box.padding=.20,point.padding=.1,force=2,max.overlaps=Inf,max.iter=70000,max.time=3,seed=71,min.segment.length=0,segment.colour='#23484a',segment.size=.27)+
  scale_fill_gradientn(colours=pal,limits=c(0,90),breaks=seq(0,90,15),name='Births with a reported numeric birthweight (%)',guide=guide_colourbar(direction='horizontal',title.position='top',barwidth=grid::unit(7.5,'cm'),barheight=grid::unit(.26,'cm')))+
  coord_sf(xlim=c(bb['xmin']-px,bb['xmax']+px),ylim=c(bb['ymin']-py,bb['ymax']+py),expand=FALSE,clip='off')+
  theme_void(base_size=12)+theme(legend.position='bottom',plot.margin=margin(7,5,0,9),legend.title=element_text(face='bold'))
 z<-data.frame(state=d$id,lo=100*r$lower,p=100*r$estimate,hi=100*r$upper)
 z<-z[order(z$state),];z$j<-rev(seq_len(nrow(z)));z$txt<-ifelse(is.na(z$lo),sprintf('%.1f   [withheld]',z$p),sprintf('%.1f  [%.1f, %.1f]',z$p,z$lo,z$hi))
 right<-ggplot(z,aes(y=j))+
  geom_hline(yintercept=z$j,colour='#e9edec',linewidth=.22)+geom_vline(xintercept=100*nat$estimate,colour='#8f735a',linetype=2,linewidth=.55)+
  geom_segment(data=z[!is.na(z$lo),],aes(x=lo,xend=hi,yend=j),linewidth=.65,colour='#497b7a')+geom_point(aes(x=p),size=1.6,colour='#144e5a')+
  geom_text(aes(x=104,label=txt),hjust=0,size=3.0,colour='#173b43')+
  scale_x_continuous(breaks=c(0,20,40,60,80,100),limits=c(-2,144),expand=c(0,0))+
  scale_y_continuous(breaks=z$j,labels=z$state,expand=expansion(add=.65))+
  labs(x='Recorded birthweight (%)',y=NULL)+theme_minimal(base_size=11)+theme(panel.grid=element_blank(),axis.text.y=element_text(size=9.4,color='#253d43'),axis.text.x=element_text(size=8.5),plot.margin=margin(10,6,9,0))
 title<-sprintf('Supplementary Figure S%d. Recording of numeric birthweight in Nigeria, %d',i,y)
 note<-if(y==2008 && coarse_2008)'The 2008 intervals reproduce an analysis using 12 zone–residence groups. The sample design used state–residence strata; the reported interval precision requires reanalysis.' else if(y==2008 && !isTRUE(strata_2008 == 74L))'The variance grouping for the supplied 2008 intervals has not been verified.' else if(y==2013)'Kebbi: none of 481 sampled eligible births had a numeric weight. Its estimated design variance was zero; the confidence interval is withheld.' else 'Intervals are pointwise 95% survey-design confidence intervals. The dashed line marks the national estimate. FCT: Federal Capital Territory.'
 sub<-sprintf('Live births 0–23 completed months before interview. National recording coverage %.1f%%; %s numeric weights among %s eligible births.',100*nat$estimate,format(nat$events,big.mark=','),format(nat$n,big.mark=','))
 detail<-ggdraw()+draw_label(title,.035,.966,hjust=0,fontface='bold',size=20,color='#123945')+
  draw_label(sub,.035,.93,hjust=0,size=12,color='#34525b')+
  draw_label('Direct survey estimates',.039,.88,hjust=0,fontface='bold',size=13,color='#20434d')+
  draw_label(if(y==2008 && coarse_2008)'State estimates and intervals from 12-group calculation' else 'State estimates and pointwise 95% confidence intervals',.578,.88,hjust=0,fontface='bold',size=12,color='#20434d')+
  draw_plot(p,x=.01,y=.065,width=.55,height=.804)+draw_plot(right,x=.573,y=.06,width=.421,height=.799)+
  draw_label(note,.035,.038,hjust=0,size=9,color='#34525b')+draw_label(sprintf('Source: Nigeria Demographic and Health Survey %d, children’s recode and survey-specific administrative boundaries. FCT: Federal Capital Territory.',y),.035,.016,hjust=0,size=9,color='#34525b')
 panel<-ggdraw()+draw_plot(p+theme(legend.position='none'),x=.0,y=.0,width=1,height=.93)+draw_label(sprintf('%s    %s',letters[i],y),x=.055,y=.965,size=14,fontface='bold',hjust=0,color='#163d46')
 list(p=p,panel=panel,detail=detail)
})
fig<-ggdraw()+draw_plot(plot_grid(plotlist=lapply(plots,'[[','panel'),ncol=2),x=0,y=.055,width=1,height=.935)+draw_grob(get_legend(plots[[1]]$p),x=0,y=.005,width=1,height=.05)
ggsave(file.path(target,'Figure_1.pdf'),fig,device=cairo_pdf,width=14,height=15)
ggsave(file.path(target,'Figure_1.png'),fig,width=14,height=15,dpi=330,bg='white')
cairo_pdf(file.path(target,'Supplementary_Figures.pdf'),width=15,height=10.6)
for(item in plots)print(item$detail);dev.off()
