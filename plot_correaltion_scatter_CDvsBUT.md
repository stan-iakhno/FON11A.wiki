```
# plots correaltion scatter-plot with the abline: colonic butyrate ~ CD
# Pearson r is 0.55 [CI95=0.25-0.76]
# t = 3.63, df = 30, p-value = 0.001044

#fetches the data from an excel file
butyrate_CD<-
  read_xlsx("C:/Users/stia/OneDrive - Norwegian University of Life Sciences/FOODSofNORWAY/FON_011/FON_011a/1_Manuscript/Caroline_fon11a/butyrate-CD.xlsx")

is.numeric(butyrate_CD$CD)
is.numeric(butyrate_CD$Richness)
# Fit regression line
corr_eqn <- function(x,y, digits = 2) {
  corr_coef <- round(cor(x, y), digits = digits)
  paste("italic(r) == ", corr_coef)
}

pl5<-ggplot(butyrate_CD, aes(x = butyrate, y = CD)) +
  geom_point(shape = 19, size = 2, aes(colour = diet)) +
  scale_color_manual(values=c("#CC79A7",
                              "#009E73"))+
 # scale_fill_manual(values=c("#CC79A7","#009E73"))
  geom_smooth(colour = "red", fill = "lightgreen", method = 'lm') +
#  ggtitle("Example") +
  ylab("crypt depth, µm") +
  xlab("colonic butyrate, µM/g digesta") +
  geom_text(x = 3, y = 3,
            label = corr_eqn(butyrate_CD$butyrate,
                             butyrate_CD$CD), parse = TRUE) +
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

cor.test(butyrate_CD$CD,butyrate_CD$butyrate)

#save the plot on the HDD
ggsave("cor001-but-CD.png",device = "png", 
       plot = pl5, 
       dpi = "retina", 
       width = 10, 
       height = 10, 
       units = "cm")
```