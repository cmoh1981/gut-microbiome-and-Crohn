#Extended Data Fig. 8b
shapiro.test(bw.TNBS.percent.DSS[which(bw.TNBS.percent.DSS$Group=='PBS'),'Body_weight']) 
shapiro.test(bw.TNBS.percent.DSS[which(bw.TNBS.percent.DSS$Group=='C.sphaerospermum'),'Body_weight'])
bartlett.test(Body_weight ~ Group, data = bw.TNBS.percent.DSS)
bartlett.test(Body_weight ~ Day, data = bw.TNBS.percent.DSS)
boxcox_result_bw.TNBS.percent.DSS = boxcox(Body_weight ~ Group * Day,data = bw.TNBS.percent.DSS)
lambdabw.TNBS.percent.DSS = boxcox_result_bw.TNBS.percent.DSS$x[which.max(boxcox_result_bw.TNBS.percent.DSS$y)]
bw.TNBS.percent.DSS$Body_weight_transformed = (bw.TNBS.percent.DSS$Body_weight^lambdabw.TNBS.percent.DSS - 1) / lambdabw.TNBS.percent.DSS
bw.TNBS.percent.DSS_model_bc = lm(Body_weight_transformed ~ Group * Day, data = bw.TNBS.percent.DSS)
bw.TNBS.percent.DSS$residuals = resid(bw.TNBS.percent.DSS_model_bc)
bw.TNBS.percent.DSS_emm = emmeans(bw.TNBS.percent.DSS_model_bc, specs = pairwise ~ Group | Day)
summary(bw.TNBS.percent.DSS_emm, adjust = "tukey")
ggplot(data = bw.TNBS.percent.DSS_clean, 
              aes(x = Day, y = Body_weight)) + 
  annotate('rect', ymin = -Inf, ymax = Inf, xmin = -Inf, xmax = 34, fill = alpha('#F6E8C3',0.4))+
  annotate('rect', ymin = -Inf, ymax = Inf, xmin = 34, xmax = Inf, fill = alpha('#DEEBF7',0.4))+
  geom_smooth(
    aes(color = Group, fill = Group),  
    method = "loess",                  
    se = TRUE,                         
    alpha = 0.3                        
  )

#Extended Data Fig. 8c
ggplot(cl.TNBS)+
  stat_summary(aes(x=Group,y=Colon_length,color = Group),
               fun.max = function(x) mean(x) + sd(x) / sqrt(length(x)),
               fun.min = function(x) mean(x) - sd(x) / sqrt(length(x)),
               geom = "errorbar",width = 0.3,linewidth=0.8)+
  labs(y='Colon length (cm)',x='')

#Extended Data Fig. 8d
ggplot(mean.HE.TNBS)+
  geom_bar(aes(x=Group,y=mean,color=Group,fill=Group),
           position = position_dodge(0.8),stat = "identity",width=0.6,
           linewidth=1)+
  geom_errorbar(aes(x=Group,ymin=mean-se,ymax=mean+se,color=Group),
                position = position_dodge(0.8),stat = "identity",width=0.4,linewidth=1)+
  labs(y='Histopathological score',x='')

#Extended Data Fig. 8e
dunn_test(Crypt.TNBS, Crypt_length ~ Group, p.adjust.method = "BH") %>%
  add_significance("p.adj")
  
 ggplot(mean.Crypt.TNBS)+
  geom_bar(aes(x=Group,y=mean,color=Group,fill=Group),
           position = position_dodge(0.8),stat = "identity",width=0.6,
           linewidth=1)+
  geom_errorbar(aes(x=Group,ymin=mean-se,ymax=mean+se,color=Group),
                position = position_dodge(0.8),stat = "identity",width=0.4,linewidth=1)+
  geom_jitter(data = Crypt.TNBS,
              aes(x=Group,y=Crypt_length,fill=Group,color=Group),
              position=position_jitterdodge(jitter.width = 0,jitter.height = 0.2,dodge.width = 0.8),
              pch = 21,stroke=0.1,size=4)

#Extended Data Fig. 8f
stat.ddCT = qpcr.table %>%
  group_by(Gene) %>%
  wilcox_test(power ~ Group) %>%
  add_significance('p') %>%
  add_xy_position(x = "Group")

ggplot(mean.TNBS.ddCT.good[which(mean.TNBS.ddCT.good$facet=='Cytokines'),])+
geom_bar(aes(x=Target.Name,y=mean,color=Group,fill=Group),
           position = position_dodge(0.8),stat = "identity",width=0.7,
           linewidth=1)+
geom_errorbar(aes(x=Target.Name,ymin=mean-se,ymax=mean+se,color=Group),
                position = position_dodge(0.8),stat = "identity",width=0.4,linewidth=1)+
geom_jitter(data = qpcr.TNBS.ddCT.good[which(qpcr.TNBS.ddCT.good$facet=='Cytokines'),],
              aes(x=Target.Name,y=power,fill=Group,color=Group),
              position=position_jitterdodge(jitter.width = 0,jitter.height = 0.1,dodge.width = 0.8),
              pch = 21,stroke=1,size=3)

#Extended Data Fig. 8g
ggplot(mean.TNBS.ddCT.good[which(mean.TNBS.ddCT.good$facet=='Barrier function'),])+
geom_bar(aes(x=Target.Name,y=mean,color=Group,fill=Group),
           position = position_dodge(0.8),stat = "identity",width=0.7,
           linewidth=1)+
geom_errorbar(aes(x=Target.Name,ymin=mean-se,ymax=mean+se,color=Group),
                position = position_dodge(0.8),stat = "identity",width=0.4,linewidth=1)+
geom_jitter(data = qpcr.TNBS.ddCT.good[which(qpcr.TNBS.ddCT.good$facet=='Barrier function'),],
              aes(x=Target.Name,y=power,fill=Group,color=Group),
              position=position_jitterdodge(jitter.width = 0,jitter.height = 0.1,dodge.width = 0.8),
              pch = 21,stroke=1,size=3)

#Extended Data Fig. 8h
ggplot(mean.TNBS.ddCT.good[which(mean.TNBS.ddCT.good$facet=='Wnt signaling pathway'),])+
geom_bar(aes(x=Target.Name,y=mean,color=Group,fill=Group),
           position = position_dodge(0.8),stat = "identity",width=0.7,
           linewidth=1)+
geom_errorbar(aes(x=Target.Name,ymin=mean-se,ymax=mean+se,color=Group),
                position = position_dodge(0.8),stat = "identity",width=0.4,linewidth=1)+
geom_jitter(data = qpcr.TNBS.ddCT.good[which(qpcr.TNBS.ddCT.good$facet=='Wnt signaling pathway'),],
              aes(x=Target.Name,y=power,fill=Group,color=Group),
              position=position_jitterdodge(jitter.width = 0,jitter.height = 0.1,dodge.width = 0.8),
              pch = 21,stroke=1,size=3)