#Extended Data Fig. 4a
ggplot(maas.activity,aes(x = Taxon, y = value, fill=association))+
  geom_tile(color = "grey") + 
  geom_text(aes(label = label),size=5) +
  theme_bw() +
  labs(x = "", y = "")+
  coord_flip()+
  scale_fill_stepsn(colors = c("#073060","#1E66AD","#4793C2","#90C5DD","#CFE5F0","#F6F7F6",
                               "#FBDCC6","#F6A683","#D55F4C","#B3182B","#68001F"),n.breaks = 11,
                    limit = c(-21,21), space = "Lab", 
                    name="association\n(−log10(qval)*coef)",
                    guide = guide_colorbar(title.position = "top",ticks = FALSE,title.hjust=0.5,barwidth = 10))

#Extended Data Fig. 4b
ggplot(na.omit(maas.activity.fecal),aes(x = Taxon, y = value, fill=association))+
  geom_tile(color = "grey") + 
  geom_text(aes(label = label),size=5) +
  theme_bw() +
  labs(x = "", y = "")+
  coord_flip()+
  scale_fill_stepsn(colors = c("#073060","#1E66AD","#4793C2","#90C5DD","#CFE5F0","#F6F7F6",
                               "#FBDCC6","#F6A683","#D55F4C","#B3182B","#68001F"),n.breaks = 11,
                    limit = c(-8,8), space = "Lab", 
                    name="association\n(−log10(qval)*coef)",
                    guide = guide_colorbar(title.position = "top",ticks = FALSE,title.hjust=0.5,barwidth = 10))

#Extended Data Fig. 4c
ggplot(level.mucosal.pca.env3, 
                        aes(y = r2,x = segment))+
  geom_col(linewidth=1,width=0.7,color="#FB6467FF",fill="#FB6467FF",alpha=0.3)+
  geom_text(aes(label = paste0('p = ',round(p.adj,3)),
                y= r2+0.02),size = 4,hjust=0.5,color='black')+
  scale_x_discrete(labels=c("Terminal ileum","Right hemicolon",
                            "Transverse colon","Left hemicolon",
                            "Rectum","Total"))

#Extended Data Fig. 4d
ggplot(level.fecal.pca.env3, 
                        aes(y = r2,x = segment))+
  geom_col(linewidth=1,width=0.7,color="#FB6467FF",fill="#FB6467FF",alpha=0.3)+
  geom_text(aes(label = paste0('p = ',round(p.adj,3)),
                y= r2+0.02),size = 4,hjust=0.5,color='black')+
  scale_x_discrete(labels=c("Terminal ileum","Right hemicolon",
                            "Transverse colon","Left hemicolon",
                            "Rectum","Total"))

#Extended Data Fig. 4e
ggplot(Spearman.SESCD,aes(x = Taxon, y = Cohort, fill=rho))+
  geom_tile(color = "grey") + 
  geom_text(aes(label = Label),size=3) +
  theme_bw() +
  labs(x = "", y = "")+
  coord_flip()+
  facet_nested(.~group,scales = 'free_x',space = 'free',
               strip = strip_themed(background_x = element_blank(),text_x=element_blank()))+
  scale_fill_stepsn(colors = c("#073060","#1E66AD","#4793C2","#90C5DD","#CFE5F0","#F6F7F6",
                               "#FBDCC6","#F6A683","#D55F4C","#B3182B","#68001F"),n.breaks = 11,
                    limit = c(-0.9,0.9), space = "Lab", 
                    name="Spearman rho",
                    guide = guide_colorbar(title.position = "top",ticks = FALSE,title.hjust=0.5,barwidth = 10))

#Extended Data Fig. 4f
ggplot(Spearman.SESCD.fecal,aes(x = Taxon, y = Cohort, fill=rho))+
  geom_tile(color = "grey") + 
  geom_text(aes(label = Label),size=3) +
  theme_bw() +
  labs(x = "", y = "")+
  coord_flip()+
  facet_nested(.~group,scales = 'free_x',space = 'free',
               strip = strip_themed(background_x = element_blank(),text_x=element_blank()))+
  scale_fill_stepsn(colors = c("#073060","#1E66AD","#4793C2","#90C5DD","#CFE5F0","#F6F7F6",
                               "#FBDCC6","#F6A683","#D55F4C","#B3182B","#68001F"),n.breaks = 11,
                    limit = c(-0.9,0.9), space = "Lab", 
                    name="Spearman rho",
                    guide = guide_colorbar(title.position = "top",ticks = FALSE,title.hjust=0.5,barwidth = 10))
