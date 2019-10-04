```
# plots PCA on the abundance of Spirochaeteceae, 16S richness, colonic butyrate
# concentration and colonic crypt depth (CD);
# it is used to display the linear model of CD length predicted from the 
# above bacterial abundance, 16S amplicon richness measured with 
# 16S rRNA gene sequencing, and colonic butyrate measured by gas chromatography
# NB! it ouputs no arrow labels. For a reason though. They are the following:
# 
 
library(ggplot2)
library(readxl)
library(ggbiplot)

#fetches the data from an excel file
Copy_of_butyrate_CD<-
  read_xlsx("C:/Users/stia/OneDrive - Norwegian University of Life Sciences/FOODSofNORWAY/FON_011/FON_011a/1_Manuscript/Caroline_fon11a/butyrate-CD.xlsx")

# PCA on the regression variables
# subset the df to contain diet, day, butyrate, faec.pr, dialister & spirochaete
# pca <- Copy_of_butyrate_CD[,c(1,3,4,20,21,24,27,8,7)]
 

pca <- Copy_of_butyrate_CD[,c(1,3,4,7,8,18,19,22,25)]

colnames(pca)[colnames(pca)=="Spirochaet."] <- "Spirochaet.__"
#preforms PCA on a subset of variables of interest, NB must be NUMERIC  
df.pca <- prcomp(pca[,c(3,4,5,8)], center = TRUE,scale. = TRUE)
summary(df.pca)
str(df.pca)
#plot
pl2<-ggbiplot(df.pca, groups = pca$diet,
         color=pca$diet,
         obs.scale = 1,
         ellipse = T,varname.adjust = -1.5,varname.size = -10) +
  theme_light()+
  scale_color_manual(values=c("#CC79A7",
                              "#009E73"))+
  scale_fill_manual(values=c("#CC79A7","#009E73"))+
  ylim(-2.55,3.05)+
  xlim(-3.5,2.1)
pl2
#save the plot on the HDD
ggsave("PCA002-CD-but-rich-spiro.png",device = "png", 
       plot = pl2, 
       dpi = "retina", 
       width = 10, 
       height = 10, 
       units = "cm")
```