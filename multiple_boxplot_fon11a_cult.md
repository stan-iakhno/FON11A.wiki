##########
pl01 <- ggplot(mdf_zipp,aes(x=day,y=value,fill=diet)) + 
  geom_boxplot(width=0.65) + 
  labs(y="logCFU / G ", x="Days PW")+
  theme(plot.title = element_text(hjust=0.5, size=12)) +
  scale_color_manual(values=c("#E69F00", 
                              "#CC79A7",
                              "#009E73"))+ 
  scale_fill_manual(values=c("#E69F00", 
                              "#CC79A7",
                              "#009E73"))+ 
#  geom_jitter(width = 0.05) +
  facet_grid(variable ~ strain) 


pl01<- pl01+theme(legend.position = c(0.175,0.940))+ 
  theme(legend.background = element_rect(fill="lightgrey",
                                         size=0.5, 
                                         linetype="solid",
                                         colour ="white")) + 
  theme(legend.title = element_blank())+ 
  theme(legend.text = element_text(colour="black", size=13))+
  ylim(6.5, 11) + 
  theme(axis.text.x = element_text(size = 15)) +
  theme(axis.text.y = element_text(size = 15)) +
  theme(axis.title=element_text(size=18))


pl01<-pl01+ theme(strip.text.x = element_text(size=13))+ 
  theme(strip.text.y = element_text(size=15))


        
pl01
> ########save
ggsave("plot.png",device = "png", plot = pl01, dpi = "retina", width = 25, height = 25, units = "cm")