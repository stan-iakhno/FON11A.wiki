library(ggplot2)
library(gtable)
library(grid)
############
LLmrgMEDIAN@sam_data$grouper<-sample_names(LLmrgMEDIAN)
#LLmrgMEAN@sam_data$grouper<-sample_names(LLmrgMEAN)

LLmrgMEDIAN@sam_data$gut_site<- sapply(strsplit(sample_names(LLmrgMEDIAN), "_"), `[`, 2)
LLmrgMEDIAN@sam_data$diet<- sapply(strsplit(sample_names(LLmrgMEDIAN), "_"), `[`, 1)
LLmrgMEDIAN@sam_data$day<- sapply(strsplit(sample_names(LLmrgMEDIAN), "_"), `[`, 3)

LLmrgMEDIAN@sam_data$diet<-as.factor(LLmrgMEDIAN@sam_data$diet)
LLmrgMEDIAN@sam_data$gut_site<-as.factor(LLmrgMEDIAN@sam_data$gut_site)
LLmrgMEDIAN@sam_data$day<-as.factor(LLmrgMEDIAN@sam_data$day)

top20 <- names(sort(taxa_sums(LLmrgMEDIAN), decreasing=TRUE))[1:20]
ps.top20 <- transform_sample_counts(LLmrgMEDIAN, function(OTU) OTU/sum(OTU))
ps.top20 <- prune_taxa(top20, ps.top20)

rab_plot<-plot_bar(ps.top20, x="grouper", fill="Genus") + geom_bar(aes(color=Genus, fill=Genus), stat="identity", position="stack")+
  facet_wrap(~gut_site*samp_day*diet,scales="free_x",ncol = 5, nrow = 3,strip.position = c("bottom"))+
   theme_linedraw() +
  scale_color_manual(values=c("#000000", "#E69F00", "#06B4E1", "#009E73", "#F0E442", "#0072B2", "#D55E00", "#CC79A7",
                              "#E69F05", "#56B8E9", "#009E23", "#F0E842", "#0072B6", "#D55E05", "#CC79A3"))+
  scale_fill_manual(values=c("#000000", "#E69F00", "#06B4E1", "#009E73", "#F0E442", "#0072B2", "#D55E00", "#CC79A7",
                             "#E69F05", "#56B8E9", "#009E23", "#F0E842", "#0072B6", "#D55E05", "#CC79A3"))+
  
  theme(strip.text.x = element_text(size = 8)) +
  theme(axis.title.x = element_blank()) +
  theme(axis.text.x = element_blank())
rab_plot