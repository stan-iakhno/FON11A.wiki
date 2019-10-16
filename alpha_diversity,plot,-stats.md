```
library(phyloseq)
ps<- ps.lulu
rm(ps.lulu)
#calculate alpha diversity for the whole ds
diversity <- estimate_richness(ps, measures = c("Observed", "Shannon", "Simpson"))
# check if the order of samples is 
#the same in the microbiome ds and the alpha diversity ds
x <- rownames(diversity)
y <- rownames(ps@sam_data)
identical(x,y)
#now we can safely append the diversity figures to the sam_data
ps.div <- merge_phyloseq(ps, sample_data(diversity))
ps <- ps.div  
ps.df <- as.data.frame(ps@sam_data)
saveRDS(ps.df, "ps.lulu.with.diversity.rds")
str(ps.df)
ps.df2<-ps.df[,c(1,2,18,31:33)]
str(ps.df2)
ps.df2 <- write.csv(ps.df2, "df2.csv")

ps.df2$gut_site <- as.factor(ps.df2$gut_site) 
ps.df2$samp_day <- as.factor(ps.df2$samp_day) 
ps.df2$feed <- as.factor(ps.df2$feed) 

str(ps.df2)

ps.m <- melt(ps.df2)
str(ps.m)

saveRDS(ps.m, "ps.lulu.with.diversity.molten.rds")



library(ggplot2)


#rearrange order of gut sites
shannon <- ps.m[ps.m$variable == "Shannon",]
shannon$gut_site <- factor(shannon$gut_site, 
                           levels = c("IL","CE","CO"), 
                           labels = c("Ileum","Cecum","Colon"))


# plot shannon
pl01 <- ggplot(shannon,aes(x=samp_day,y=value, fill=feed)) + 
  geom_boxplot(width=0.65) + 
  labs(y="Shannon index ", x="Days PW")+
  theme(plot.title = element_text(hjust=0.5, size=12)) +
  scale_color_manual(values=c("#E69F00", 
                              "#CC79A7",
                              "#009E73"))+ 
  scale_fill_manual(values=c("#E69F00", 
                             "#CC79A7",
                             "#009E73"))+ 
  #  geom_jitter(width = 0.05) +
  facet_grid(~gut_site, scales = "free_y") +theme_linedraw() +
  theme(legend.title = element_text(hjust = 0.5)) + 
  theme(legend.background = element_rect(fill="white",
                                         size=0.3, 
                                         linetype="solid",
                                         colour ="black"))
pl01
########save
ggsave("plot.png",device = "png", plot = pl01, dpi = "retina", width = 12, height = 6, units = "cm")

#save table for the manuscript
write.csv((group_by(shannon, samp_day, feed, gut_site) %>%
  summarise(median_shannon = median(value), IQR_shannon = IQR(value))), "median_iqr_shannon_lulu.csv")

#do statistics 
s_stat<-shannon[shannon$gut_site == "Ileum" & 
                  shannon$samp_day != "14" & 
                  shannon$feed != "yeast",]
s_stat
wilcox.test(s_stat$value ~ s_stat$samp_day,
            paired = F, 
            conf.int=T)
```
