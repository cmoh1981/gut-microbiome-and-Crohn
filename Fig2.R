#Fig. 2a
for (h in 1:length(unique(factor.cat$Category))){
  partition.var = varpart(level.env, 
                          env.type[factor.cat[which(factor.cat$Category == unique(factor.cat$Category)[h]),'Fac']],
                          env.type[factor.cat[which(factor.cat$Category != unique(factor.cat$Category)[h]),'Fac']], 
                          transfo="hel",chisquare = FALSE)
  rda.vpa[h,2] = partition.var$part$fract$R.squared[1]
  rda.vpa[h,3] = partition.var$part$fract$Adj.R.squared[1]
}

rda.vpa = data.frame(rda.vpa)
rda.vpa$fract.adj.R2 = round(as.numeric(rda.vpa$fract.adj.R2),5)
rda.vpa$fract.R2 = round(as.numeric(rda.vpa$fract.R2),5)
rda.vpa$Category1 = gsub("_", " ", rda.vpa$Category)

ggplot(rda.vpa, aes(y = reorder(Category1,fract.adj.R2,decreasing = F),
                           x = fract.adj.R2,fill=Category,color=Category))+
  geom_col(linewidth=1,width=0.7)
  
#Fig. 2b
ggplot() +
  geom_polygon(data = plevel.M.data,mapping = aes(x = x, y = y, group = group, fill = group),
               colour = "white",linewidth =0.8) +
  facet_nested(Disease~Cohort)

#Fig. 2c
ggplot(data = level.rda.site.scaling1, aes(x=RDA1, y=RDA2)) +
  geom_point(size=1.8, aes(x=RDA1, y=RDA2,color=Disease,fill=Disease),
             pch = 21,stroke=0.1,alpha = 0.5)

ggplot()+
  geom_density(data = level.rda.site.scaling1, aes(RDA1, fill = Cohort, colour = Cohort),linewidth = 0.7)
  
ggplot()+
  geom_density(data = level.rda.site.scaling1, aes(RDA2, fill = Cohort, colour = Cohort),linewidth = 0.7)
  
ggplot(level.rda.site.scaling1[which(level.rda.site.scaling1$Cohort=='1'),],
               aes(x=RDA1, y=RDA2)) +
  scale_x_continuous(limits =ggplot_build(F3.6.1)$layout$panel_scales_x[[1]]$range$range) + 
  scale_y_continuous(limits =ggplot_build(F3.6.1)$layout$panel_scales_y[[1]]$range$range) + 
  geom_point(size=1.8, aes(x=RDA1, y=RDA2,color=Disease,fill=Disease),
             pch = 21,stroke=0.1,alpha = 0.5)
			 
gplot(level.rda.site.scaling1[which(level.rda.site.scaling1$Cohort=='2'),],
               aes(x=RDA1, y=RDA2)) +
  scale_x_continuous(limits =ggplot_build(F3.6.1)$layout$panel_scales_x[[1]]$range$range) + 
  scale_y_continuous(limits =ggplot_build(F3.6.1)$layout$panel_scales_y[[1]]$range$range) + 
  geom_point(size=1.8, aes(x=RDA1, y=RDA2,color=Disease,fill=Disease),
             pch = 21,stroke=0.1,alpha = 0.5)
			 
#Fig. 2d
ggplot(diversity_act[which(level_diversity$Type=='M'),]) +
  geom_boxplot(aes(x=CD_activity, y=shannon,color = CD_activity,fill = CD_activity),
               width=0.75,position=position_dodge(width=1),
               size=0.75,outlier.shape = NA) + 
  geom_jitter(aes(x=CD_activity, y=shannon,color = CD_activity,fill = CD_activity),
              position=position_jitterdodge(jitter.width = 1,jitter.height = 0,dodge.width = 0.5),
              pch = 21,stroke=0.1,alpha = 0.5) +
  geom_smooth(aes(x=activity, y=shannon) , linewidth = 1, 
              method = "lm", se=TRUE, color="#244B7A",fill="#558ebd", formula = y ~ x)

#Fig. 2e
gplot(diversity_act[which(level_diversity$Type=='M'),]) +
  geom_boxplot(aes(x=CD_activity, y=simpson,color = CD_activity,fill = CD_activity),
               width=0.75,position=position_dodge(width=1),
               size=0.75,outlier.shape = NA) + 
  geom_jitter(aes(x=CD_activity, y=simpson,color = CD_activity,fill = CD_activity),
              position=position_jitterdodge(jitter.width = 1,jitter.height = 0,dodge.width = 0.5),
              pch = 21,stroke=0.1,alpha = 0.5) +
  geom_smooth(aes(x=activity, y=simpson) , linewidth = 1, 
              method = "lm", se=TRUE, color="#244B7A",fill="#558ebd", formula = y ~ x)

#Fig. 2f
ggplot(data=level.pcoa,aes(x=PC1,y=PC2,color=CD_activity,fill=CD_activity,
                                   shape=CD_activity,label=CD_activity))+
  geom_point(size=1.8,pch = 21,stroke=0.1,alpha = 0.5)+
  geom_enterotype()