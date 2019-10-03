```
ps.tree <- merge_phyloseq(ps, fitGTR2$tree)
ps<- ps.tree
saveRDS(ps, "LULU.with.tree.rds")

ps@sam_data$feed <- as.factor(ps@sam_data$feed)
ps@sam_data$samp_day <- as.factor(ps@sam_data$samp_day)
ps@sam_data$gut_site <- as.factor(ps@sam_data$gut_site)
ps@sam_data$adg<-(ps@sam_data$weight_sampling_day - 
                    ps@sam_data$weight_start)/
  as.numeric(ps@sam_data$samp_day)  
ps@sam_data$adg <- signif(ps@sam_data$adg, digits = 3 )
write.csv(ps@sam_data$pig_id, "pig_id.csv")
x <- as.character(pig_id)
pig_id
ps@sam_data$pig_identity <- NULL
z <- ps@sam_data$pig_identity
which(z %in% c(253,257,260,263))
ps@sam_data$pig_identity_3 <- ps@sam_data$pig_identity 
ps@sam_data$pig_identity_3[1:6] <- NULL
ps@sam_data$pig_identity_3
which(ps@sam_data$pig_identity == 253)
piggy<- as.data.frame(ps@sam_data$pig_identity)  
piggy
piggy$group <- "not important"
piggy$group
piggy$group[piggy$`ps@sam_data$pig_identity` %in% c(253,257,260,263)] <- "important"  

piggy$group_1 <- piggy$`ps@sam_data$pig_identity`
piggy$group_1
piggy$group_1[piggy$group=="important"] <- piggy$`ps@sam_data$pig_identity`[piggy$`ps@sam_data$pig_identity`=="important"]
piggy$group
df$d[df$a==5] <- 0
df$d[df$a==6] <- df$b[df$a==6]
# Transform data to proportions as appropriate for Bray-Curtis distances
ps.prop <- transform_sample_counts(ps, function(otu) otu/sum(otu))
ord.nmds.bray <- ordinate(ps, method="MDS", distance="bray")
pl <- plot_ordination(ps.prop, 
                      ord.nmds.bray, 
                      color="feed", 
                      shape = "gut_site",
                      label = "pig_identity",
                      title="PCoA"
                      ) +
  theme_linedraw() +
  theme(plot.title = element_text(hjust = 0.5)) 
  
pl
ggsave("pcoa.png",
       device = "png", 
       plot = pl, dpi = "retina", width = 15, height = 10, units = "cm")
```