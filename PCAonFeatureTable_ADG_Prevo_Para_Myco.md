```
# prepares a dataframe of relative abundace feature table for PCA analysis
# plots PCA of on the matrix containing ADG, Mycoplasmataceae, Paraprevotellaceae,
# and Prevotellaceae varibles
# NB! the arrow labels are minimal in size 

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
colnames(familyLevelFeatureTable) <- paste0(taxNames$Family)
colnames(familyLevelFeatureTable)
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
df.pca <- prcomp(j[,c(31,68,96,101)], center = T,scale. = T)
summary(df.pca)
str(df.pca)
#plot
dev.off()
pl2<-ggbiplot(df.pca, groups = j$diet,
              color=j$diet,
              obs.scale = 1,
              ellipse = T,varname.adjust = 1.05,varname.size = 0.00000000000000001) +
  theme_light()+
  ylim(-2.5,2.5) +
  xlim(-2.5,2.5) +
  scale_color_manual(values=c("#CC79A7",
                              "#009E73"))+
  scale_fill_manual(values=c("#CC79A7","#009E73"))
pl2
#save the plot on the HDD
ggsave("PCA003-adg-para-prev-myco-no-labels.png",device = "png", 
       plot = pl2, 
       dpi = "retina", 
       width = 10, 
       height = 10, 
       units = "cm")
linearModel<-lm(j$adg~j$`o__Bacteroidales;f__[Paraprevotellaceae]`+
                  j$`o__Bacteroidales;f__Prevotellaceae`+
                  j$`o__Mycoplasmatales;f__Mycoplasmataceae`)
summary(linearModel)
colnames(j)

```