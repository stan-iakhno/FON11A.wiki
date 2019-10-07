```
# plots correaltion scatter-plot with the abline: colonic butyrate ~ faecalibacterium
#                                Estimate   SE         t value  Pr(>|t|)    
#(Intercept)                     7.8238     0.9567     8.178    3.96e-09 ***
# Faecalibacterium              1116.8538   188.8648   5.914    1.78e-06 ***
#Residual standard error: 3.343 on 30 degrees of freedom
#Adjusted R-squared:  0.5229 
#F-statistic: 34.97 on 1 and 30 DF,  p-value: 1.776e-06


library(readxl)

#fetches the data from an excel file
butyrate_CD<-
  read_xlsx("C:/Users/stia/OneDrive - Norwegian University of Life Sciences/FOODSofNORWAY/FON_011/FON_011a/1_Manuscript/Caroline_fon11a/butyrate-CD.xlsx")

pl5<-ggplot(butyrate_CD, aes(x = butyrate, y =(Faecalibacterium))) +
  geom_point(shape = 19, size = 2, aes(colour = diet)) +
  scale_color_manual(values=c("#CC79A7",  "#009E73"))+
  # scale_fill_manual(values=c("#CC79A7","#009E73"))
  geom_smooth(colour = "red", fill = "lightgreen", method = 'lm') +
  #  ggtitle("Example") +
  ylab("Faecalibacterium abundance") +
  xlab("colonic butyrate, µM/g digesta") +
  theme(legend.key = element_blank(),
        legend.background = element_rect(colour = 'black'),
        legend.position = "bottom",
        legend.title = element_blank(),
        plot.title = element_text(lineheight = .8, face = "bold", vjust = 1),
        axis.text.x = element_text(size = 11, vjust = 0.5,
                                   hjust = 1, colour = 'black'),
        axis.text.y = element_text(size = 11, colour = 'black'),
        axis.title = element_text(size = 10, face = 'bold'),
        axis.line = element_line(colour = "black"),
        plot.background = element_rect(colour = 'black', size = 1),
        panel.background = element_blank()) +
  theme_minimal()
pl5

cor.test(butyrate_CD$Faecalibacterium,butyrate_CD$butyrate)
linmod<-lm(butyrate_CD$butyrate~butyrate_CD$Faecalibacterium)
summary(linmod)
#save the plot on the HDD
ggsave("cor003-but-faec.png",device = "png", 
       plot = pl5, 
       dpi = "retina", 
       width = 12, 
       height = 10, 
       units = "cm")

```