```
# prepares a dataframe of relative abundace feature table for PCA analysis

library(phyloseq); library(ggplot2)
#fetches the phyloseq object from the RDS file
PS <- 
  readRDS("C:/Users/stia/OneDrive - Norwegian University of Life Sciences/FOODSofNORWAY/FON_011/FON_011a/1_Manuscript/R_files_fon011/PS.APR.19/getting_there/PS_BY_SIT_DAY/LU11CO.rds")


#melts down the PS object to have a better overview of the taxa
meltPS<-psmelt(PS)

#checks for present taxa
table(meltPS$Genus)

#agglomerates at the genus level
PSa<-tax_glom(PS,
              taxrank="Family",
              NArm=TRUE)
#converts counts in the feature-table to relative abundancies
PSat <- transform_sample_counts(PSa, function(otu) otu/sum(otu))

#converts PS object to a dataframe 
familyLevelFeatureTable<-as.data.frame(otu_table(PSat))

#converts PS object to a dataframe and gives columns meaningful taxonomies 
taxNames<-as.data.frame(PSat@tax_table@.Data)
colnames(familyLevelFeatureTable) <- paste0(taxNames$Order, ";",taxNames$Family)

#converts PS object metadata to a dataframe meatdata  
metadata<-as.data.frame(PSat@sam_data@.Data)
colnames(metadata) <- PSat@sam_data@names

#makes ADG column

metadata$adg <- (metadata$weight_sampling_day-metadata$weight_start)/
  metadata$samp_day

#merge the feature-table df and metadata df
library(plyr)
familyLevelFeatureTable$id2<-rownames(familyLevelFeatureTable)
j<-join(metadata, familyLevelFeatureTable,
     type = "inner", "id2")
#remove baseline diet

j <- j[j$diet != "b",]


library(ggbiplot)
# PCA on the regression variables
# subset the df to contain diet, day, butyrate, faec.pr, dialister & spirochaete
# pca <- Copy_of_butyrate_CD[,c(1,3,4,20,21,24,27,8,7)]


#preforms PCA on a subset of variables of interest, NB must be NUMERIC  
df.pca <- prcomp(j[,c(6,7,9,31,32,44,45,58,60,61,62,65,66,74, 79,81,82,83,84,88,89,90,97,104,105,107,111)], center = T,scale. = T)
summary(df.pca)
str(df.pca)
#plot
pl2<-ggbiplot(df.pca, groups = j$diet,
              color=j$diet,
              obs.scale = 1,
              ellipse = T,varname.adjust = 1,varname.size = 5) +
  theme_light()+
  scale_color_manual(values=c("#CC79A7",
                              "#009E73"))+
  scale_fill_manual(values=c("#CC79A7","#009E73"))
pl2
#save the plot on the HDD
ggsave("taxa.png",device = "png", 
       plot = pl2, 
       dpi = "retina", 
       width = 30, 
       height = 30, 
       units = "cm")

plot(j$adg,j$`o__Bacteroidales;f__Prevotellaceae`)
```