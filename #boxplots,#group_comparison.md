df<-fon11_TSC_All
df$diet<-factor(df$diet,levels=c(0,1,2), labels = c("baseline","ctrl","yeast"))
df2<-cbind.data.frame(df$sl_day,df$diet,df$tsc_jej_log,df$tsc_ile_log,df$tsc_cec_log,df$tsc_col_log)
##########
#rename columns
##########
names(df2)<-c("day","diet","jejunum","ileum","cecum","colon")
df
saveRDS(df2, "TSC.df.ready.rds")
##########
library(reshape2)
install.packages("extrafont");library(extrafont)
font_import("Courier")
melt_df3 <-melt(df2)
##########
pl01 <- ggplot(melt_df3,aes(x=day,y=value,fill=diet)) + 
  geom_boxplot(width=0.65) + 
  labs(y="logCFU / g ", x="day post weaning", title="Clostridium perfringens")+
  theme(plot.title = element_text(hjust=0.5)) +
  scale_color_manual(values=c("#E69F00", 
                              "#CC79A7",
                              "#009E73"))+ 
  scale_fill_manual(values=c("#E69F00", 
                              "#CC79A7",
                              "#009E73"))+ 
#  geom_jitter(width = 0.05) +
  facet_wrap(~variable, scales="free_x", ncol = 4)
  


pl01+theme(legend.position = c(0.915, 0.155))+ 
  theme(legend.background = element_rect(fill="lightgrey",
                                         size=0.5, 
                                         linetype="solid",
                                         colour ="white")) + 
  theme(legend.title = element_blank())

##########save
ggsave("name.png",device = "png", plot = pl01, dpi = "retina", width = 25, height = 13, units = "cm")





##########
library(ggplot2)
pl <- ggplot(df,aes(x=sl_day,y=df$tsc_jej_log,color=diet,group=diet)) +
  geom_line(stat="summary",stat_ =list(fun.x="mean"), position="identity") +
  geom_point(stat="summary",stat_params=list(fun.y="mean"),position="identity") +
  stat_summary(fun.data = "mean_se", geom="errorbar", width=0.1, position="identity") +
  scale_color_manual(values=c("#E69F00", 
                              "#CC79A7",
                              "#009E73"))
pl
##########
m<-df[(df$diet == "ctrl" & df$sl_day == "2"),]
##########