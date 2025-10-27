#Extended Data Fig. 3a
ggplot(rda.pie.adj[-1,], aes(x="", y=Proportion, fill=rownames(rda.pie.adj[-1,]))) +
  geom_bar(stat="identity", width=1,color="white") +
  theme_void()
  
#Extended Data Fig. 3b
for (h in 1:ncol(env.type)){
  factor.vpa[h,2] = RsquareAdj(rda(level.hel,env.type[h], scale = FALSE))$r.squared
  factor.vpa[h,3] = RsquareAdj(rda(level.hel,env.type[h], scale = FALSE))$adj.r.squared
  factor.vpa[h,4] = anova(rda(level.hel,env.type[h], scale = FALSE))[1,4]
}

factor.vpa = data.frame(factor.vpa)
factor.vpa$fract.adj.R2 = round(as.numeric(factor.vpa$fract.adj.R2),5)
factor.vpa$fract.R2 = round(as.numeric(factor.vpa$fract.R2),5)
factor.vpa$fdr = p.adjust(factor.vpa$p, method = 'fdr')
factor.vpa = merge(factor.cat,factor.vpa,by='Fac')
factor.vpa$Factor = gsub("_", " ", factor.vpa$Fac)
factor.vpa$Factor[factor.vpa$Factor=='CD HC'] = 'CD versus HC'
factor.vpa$Label =  if_else(factor.vpa$fdr<0.001,"***",
                            if_else(factor.vpa$fdr<0.01,"**",
                                    if_else(factor.vpa$fdr<0.05,"*","")))

ggplot(factor.vpa, aes(reorder(Factor,fract.adj.R2,decreasing = F),fract.adj.R2,fill=Category,color=Category))+
  geom_col()
  
#Extended Data Fig. 3c
ggplot(level.rda.site.scaling1,aes(x=RDA1, y=RDA2)) +
  geom_point(size=2.4, aes(x=RDA1, y=RDA2,color=Cohort,fill=Cohort,shape=Cohort))

#Extended Data Fig. 3d
ggplot(smd)+
  geom_point(aes(x=cohen.d,y=Family, color=Cohort),position = position_dodge(width = 0.6))+
  geom_errorbarh(aes(xmin=lower, xmax=upper,y=Family, color=Cohort),
                 height=0.3,position = position_dodge(width = 0.6))+
  geom_vline(xintercept = 0, linetype = "dashed", color = "#525252")

#Extended Data Fig. 3e
ggplot(level_diversity[which(level_diversity$Type=='M'),], aes(x=Disease, y=chao1, 
                                                                      color=Disease, fill = Disease)) +
  geom_boxplot(width=0.45,position=position_dodge(width=1),size=0.75,outlier.shape = NA) + 
  geom_jitter(position=position_jitterdodge(jitter.width = 0.3,jitter.height = 0,dodge.width = 0.5),
              pch = 21,stroke=0.1,alpha = 0.5)

#Extended Data Fig. 3f
ggplot(level_diversity[which(level_diversity$Type=='M'),], aes(x=Disease, y=shannon, 
                                                                       color=Disease, fill = Disease)) +
  geom_boxplot(width=0.45,position=position_dodge(width=1),size=0.75,outlier.shape = NA) + 
  geom_jitter(position=position_jitterdodge(jitter.width = 0.3,jitter.height = 0,dodge.width = 0.5),
              pch = 21,stroke=0.1,alpha = 0.5)

#Extended Data Fig. 3g
ggplot(level_diversity[which(level_diversity$Type=='M'),], aes(x=Disease, y=simpson, 
                                                                       color=Disease, fill = Disease)) +
  geom_boxplot(width=0.45,position=position_dodge(width=1),size=0.75,outlier.shape = NA) + 
  geom_jitter(position=position_jitterdodge(jitter.width = 0.3,jitter.height = 0,dodge.width = 0.5),
              pch = 21,stroke=0.1,alpha = 0.5)

#Extended Data Fig. 3h
ggplot(level_diversity[which(level_diversity$Type=='M'),], aes(x=Disease, y=Pielou_evenness, 
                                                                       color=Disease, fill = Disease)) +
  geom_boxplot(width=0.45,position=position_dodge(width=1),size=0.75,outlier.shape = NA) + 
  geom_jitter(position=position_jitterdodge(jitter.width = 0.3,jitter.height = 0,dodge.width = 0.5),
              pch = 21,stroke=0.1,alpha = 0.5)
			  
#Extended Data Fig. 3i
ggplot(diversity_act[which(level_diversity$Type=='M'),]) +
  geom_boxplot(aes(x=CD_activity, y=chao1,color = CD_activity,fill = CD_activity),
               width=0.6,position=position_dodge(width=1),
               size=0.75,outlier.shape = NA) + 
  geom_jitter(aes(x=CD_activity, y=chao1,color = CD_activity,fill = CD_activity),
              position=position_jitterdodge(jitter.width = 1,jitter.height = 0,dodge.width = 0.5),
              pch = 21,stroke=0.1,alpha = 0.5) +
  geom_smooth(aes(x=activity, y=chao1) , linewidth = 1, 
              method = "lm", se=TRUE, color="#244B7A",fill="#558ebd", formula = y ~ x)
			  
#Extended Data Fig. 3j
ggplot(diversity_act[which(level_diversity$Type=='M'),]) +
  geom_boxplot(aes(x=CD_activity, y=Pielou_evenness,color = CD_activity,fill = CD_activity),
               width=0.75,position=position_dodge(width=1),
               size=0.75,outlier.shape = NA) + 
  geom_jitter(aes(x=CD_activity, y=Pielou_evenness,color = CD_activity,fill = CD_activity),
              position=position_jitterdodge(jitter.width = 1,jitter.height = 0,dodge.width = 0.5),
              pch = 21,stroke=0.1,alpha = 0.5) +
  geom_smooth(aes(x=activity, y=Pielou_evenness) , linewidth = 1, 
              method = "lm", se=TRUE, color="#244B7A",fill="#558ebd", formula = y ~ x)		  
