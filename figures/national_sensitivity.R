suppressPackageStartupMessages(library(ggplot2))
suppressPackageStartupMessages(library(cowplot))
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L) stop("Usage: Rscript figures/national_sensitivity.R CORRECTED_RESULTS OUTPUT_DIRECTORY", call. = FALSE)
src <- normalizePath(args[1], mustWork = TRUE)
dst <- args[2]
dir.create(dst, recursive = TRUE, showWarnings = FALSE)
if (!dir.exists(dst)) stop("Unable to create the figure output directory.")
years <- c(2008, 2013, 2018, 2024)
s <- do.call(rbind, lapply(years, function(yr) {
  tab <- read.csv(file.path(src, sprintf("selection_estimates_%d.csv", yr)))
  tab <- tab[startsWith(tab$term, "national:"), ]
  data.frame(year = factor(yr, levels = rev(years)), term = sub("national:", "", tab$term), pct = 100 * tab$estimate)
}))
themes <- theme_classic(base_size = 12) + theme(axis.title.y = element_blank(), plot.title = element_text(face="bold",size=14), axis.line.y = element_blank(), legend.title = element_blank(), legend.position = "bottom", panel.grid.major.x = element_line(colour = "grey90"), plot.margin=margin(10,12,8,12))
keys <- c("mnar_half","mar_imputation","mnar_double")
nm <- c("Half the odds","Equal odds","Twice the odds")
p1 <- ggplot(subset(s,term %in% keys), aes(pct,year)) +
  geom_line(aes(group=year), colour="grey70", linewidth=1) +
  geom_point(aes(colour=term,shape=term),size=3.5) +
  scale_colour_manual(values=setNames(c("#0072B2","#303944","#B65309"),keys),breaks=keys,labels=nm) +
  scale_shape_manual(values=setNames(c(16,18,17),keys),breaks=keys,labels=nm) +
  scale_x_continuous(limits=c(0,30),breaks=seq(0,30,5)) +
  labs(title="a   Assumed odds among births without a weight",x="Low birthweight prevalence (%)") + themes
slo <- subset(s,term=="lower_bound")
shi <- subset(s,term=="upper_bound")
bw <- merge(slo,shi,by="year")
p2 <- ggplot(bw,aes(y=year)) + geom_segment(aes(x=pct.x,xend=pct.y,yend=year),colour="#1C6076",linewidth=2) +
  geom_point(aes(x=pct.x),size=2.8,colour="#1C6076") + geom_point(aes(x=pct.y),size=2.8,colour="#1C6076") +
  scale_x_continuous(limits=c(0,100),breaks=seq(0,100,20)) +
  labs(title="b   Range with no assumption about missing outcomes",x="Low birthweight prevalence (%)") + themes
fig <- plot_grid(p1,p2,ncol=1,align="v",axis="lr",rel_heights=c(1.13,1))
ggsave(file.path(dst,"Figure_2.pdf"),fig,device=cairo_pdf,width=7.6,height=6.9)
ggsave(file.path(dst,"Figure_2.png"),fig,width=7.6,height=6.9,dpi=330,bg="white")
