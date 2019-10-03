```
library(ggplot2)
library(phyloseq)
library(reshape2)
CO_D7to14<- subset_samples(LU11CO, samp_day != 0)
df <- as.data.frame(CO_D7to14@sam_data)

df3 <-as.data.frame(cbind(df$samp_day,df$feed, df$acetic_acid, df$propionic_acid, df$butyric_acid, df$total_scfa))
colnames(df3) <- c("day", "feed", "acetate", "propionate", "butyrate", "total SCFA")
df3$acetate <- as.double(df3$acetate)
df3$propionate <- as.double(df3$propionate)
df3$butyrate <- as.double(df3$butyrate)
df3$`total SCFA` <- as.double(df3$`total SCFA`)

dfm <- melt(df3, measure.vars  = c("acetate", "propionate", "butyrate","total SCFA"))
dfm$value <- as.numeric(dfm$value)
dfm$day <- factor(dfm$day, levels = c(7, 14), labels = c("day 7 PW", "day 14 PW"))
dfm$feed <- as.factor(dfm$feed)
############
dfm_tot_7 <- dfm[dfm$variable =="total SCFA" & dfm$day == "14",]
wilcox.test(data = dfm_tot_7, value ~ feed)


##########
pl01 <- ggplot(dfm[dfm$variable=="acetate",],aes(x=variable,y=value,fill=feed)) + 
  geom_boxplot(width=0.65) + 
  labs(y="VFA concentration, µmol/g", x="Days PW")+
  theme(plot.title = element_text(hjust=0.5, size=12)) +
  scale_color_manual(values=c("#CC79A7",
                              "#009E73"))+ 
  scale_fill_manual(values=c(
                             "#CC79A7",
                             "#009E73")) + 
  facet_wrap(~day*variable, scales = "free_x", nrow = 2 ) +
  theme_linedraw() +
  theme(axis.title.y = element_blank())

pl01 <- pl01 + theme(legend.title = element_text(hjust = 0.5)) +
  theme(axis.title.x = element_blank(), axis.text.x = element_blank())

pl01
> ########save
ggsave("plot.png",device = "png", plot = pl01, dpi = "retina", width = 8, height = 15, units = "cm")
##########
##########
pl02 <- ggplot(dfm[dfm$variable=="butyrate",],aes(x=variable,y=value,fill=feed)) + 
  geom_boxplot(width=0.65) + 
  labs(y="VFA concentration, µmol/g", x="Days PW")+
  theme(plot.title = element_text(hjust=0.5, size=12)) +
  scale_color_manual(values=c("#CC79A7",
                              "#009E73"))+ 
  scale_fill_manual(values=c(
    "#CC79A7",
    "#009E73")) + 
  facet_wrap(~day*variable, scales = "free_x", nrow = 2 ) +
  theme_linedraw() 

pl02 <- pl02 + theme(legend.title = element_text(hjust = 0.5)) + theme(legend.position="none") +
  theme(axis.title.x = element_blank(), axis.text.x = element_blank(), )

pl02
> ########save
  ggsave("plot2.png",device = "png", plot = pl02, dpi = "retina", width = 6, height = 15, units = "cm")
```