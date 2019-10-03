```
library(readxl)
library(ggplot2)
#pull the metadata file
butyrate_CD <- read_excel("butyrate-CD.xlsx")
# checks if the factors are indeed factors
is.factor(butyrate_CD$day)
is.factor(butyrate_CD$diet)

#its FALSE
#converts the factor variable to a proper format
butyrate_CD$day<- as.factor(butyrate_CD$day)
#makes a factor with proper labels
butyrate_CD$diet2<- factor(butyrate_CD$diet, labels = c(y="yeast", c="control"))
#sanity check
butyrate_CD$diet2

#plot the body layer
pl01 <- ggplot(data = butyrate_CD,aes(x=day,y=CD,fill=diet2)) + 
  geom_boxplot(width=0.35, outlier.colour = "white") + 
  labs(y="VFA concentration, µmol/g", x="Days PW")+
  theme(plot.title = element_text(hjust=0.5, size=12)) +
  #apply custom colours planned for the two diets
  scale_color_manual(values=c("#CC79A7",
                              "#009E73"))+
  scale_fill_manual(values=c("#CC79A7","#009E73")) +
  #plot individual values overlapping with the boxes
  geom_point(color="brown", size=0.5, position = position_dodge(width = 0.40)) +
  #apply a theme
  theme_minimal() # +theme(axis.title.y = element_blank())
  
#positioning and sizing of the legend box

pl01 <- pl01 + theme(legend.title = element_text(hjust = 0.5)) +
  labs(x="days PW", y="crypth depth in μm", title = "A")+ 
  theme(legend.position = c(0.175,0.840))+ 
  theme(legend.background = element_rect(color = "black",
                                         size=0.2, 
                                         linetype="solid")) + 
  theme(legend.title = element_blank())+ 
  theme(legend.text = element_text(colour="black", size=10))+
  ylim(500, 850) + 
  theme(axis.text.x = element_text(size = 12)) +
  theme(axis.text.y = element_text(size = 12)) +
  theme(axis.title=element_text(size=12))

#sanity check
pl01
#save to HDD
ggsave("plot.png",device = "png", plot = pl01, dpi = "retina", width = 7, height = 7, units = "cm")

```