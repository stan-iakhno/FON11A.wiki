```
rab_plot<-plot_bar(ps.top20, x="grouper", fill="Family") + 
geom_bar(aes(color=Family, fill=Family), stat="identity", position="stack")+
  facet_wrap(~gut_site*samp_day*diet,scales="free_x",
  	ncol = 5, 
  	nrow = 3,
  	strip.position = c("bottom")) +
   theme_linedraw() +
  scale_color_manual(values=c("#CC79A7", "#E69F00", "#06B4E1", "#009E73", 
  	"#F0E442", "#0072B2", "#D55E00", "#CC19A7",
                              "#E69F05", "#56B8E9", "#009E23", "#F0E842", 
                              "#0072B6", "#D55E05", "#CC79A3"))+
  scale_fill_manual(values=c( "#CC79A7", "#E69F00", "#06B4E1", "#009E73", 
  	"#F0E442", "#0072B2", "#D55E00", "#CC19A7",
                             "#E69F05", "#56B8E9", "#009E23", "#F0E842", 
                             "#0072B6", "#D55E05", "#CC79A3"))+
  labs(y = "Relative abundance")+
  theme(legend.title = element_text(hjust = 0.5))+
  theme(strip.text.x = element_text(size = 8)) +
  theme(axis.title.x = element_blank()) +
  theme(axis.text.x = element_blank())
rab_plot
```