library(ggplot2);library(phyloseq);library(reshape2)
df7<- df[df$day==7,]
df14<- df[df$day==14,]

dfm <- melt(df, id.vars = c("day", "diet"))
dfm$value<-factor(x = dfm$value,ordered = T, levels=c("none","half","one", "two"))
ggplot(dfm, aes(x=diet, y=value, color=diet))+
  geom_histogram(stat="identity")+
  facet_wrap(variable~diet)            
summary(df)
table(dfm)
dfmt <- table(dfm)
dfmt

table(dfmt)
dfm$value <- as.factor(dfm$value)
library(dplyr)

library(plyr)
library(data.table)
ddply(dfm, .(day,diet), summarize, Sum=sum(value))
dfm.1<-dfm
dfm.1$id<-paste0(dfm.1$day," ",dfm.1$diet)
dfm.1$id
dfm.1.DT<- as.data.table(dfm.1)
setkey(dfm.1.DT,id)
dfm.1.DT[,Item_Name := as.character(value)]
dfm.1.DT[,list(Item_Name =paste(value,collapse=" + "),
         Quantity=sum(value)),
   by=key(DT)]

dfm.2 <-as.data.frame(dfm.1[,c(3,4,5)])
FT<-as.data.frame(table(dfm.2$id,dfm.2$variable,dfm.2$value))


write.csv(FT,"FT.csv")
#in excel I split ID into two columns:day and diet
FT2$histology_score<-factor(FT2$value, ordered = T,
                   levels = c('none',
                              'half',
                              'one',
                              'two'))
# Change histogram plot line colors by groups
ggplot(FT2, aes(x=variable, y=Freq, fill=histology_score))+
  geom_bar(stat="identity")+
  facet_grid(.~diet)+
  coord_flip()+
  labs(y = "Frequency", x="Histology analysis")+
  theme_minimal()



# ALTERNATIVE ORDER
FT$variable
ft<-FT
ft$variable <- as.character(ft$variable)
ft$variable<- factor(ft$variable, levels=unique(ft$variable))
ft$variable <- factor(ft$variable, levels=c("diagnose",
                                            "LP_eosinophils",
                                            "LP_lymphocytes_&_plasma cells",
                                            "LP_macrophages", 
                                            "LP_neutrophils",
                                            "crypt_abscess",
                                            "intra-epithelial_lymphocytes",
                                            "epithelial_damage"))


ft$variable
# Change histogram plot line colors by groups
library(ggplot2)
ggplot(ft, aes(x=variable, y=Freq, fill=value))+
  geom_bar(stat="identity")+
  facet_grid(.~diet)+
  coord_flip()+
  labs(y = "Frequency", x="Histology analysis")+
  theme_minimal()


