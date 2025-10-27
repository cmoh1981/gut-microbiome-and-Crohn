#Extended Data Fig. 7b
shapiro.test(bw.CT.percent.DSS[which(bw.CT.percent.DSS$Group=='PBS'),'Body_weight']) 
shapiro.test(bw.CT.percent.DSS[which(bw.CT.percent.DSS$Group=='C.sphaerospermum'),'Body_weight'])
bartlett.test(Body_weight ~ Group, data = bw.CT.percent.DSS)
bartlett.test(Body_weight ~ Day, data = bw.CT.percent.DSS)
boxcox_result_bw.CT.percent.DSS = boxcox(Body_weight ~ Group * Day,data = bw.CT.percent.DSS)
lambdabw.CT.percent.DSS = boxcox_result_bw.CT.percent.DSS$x[which.max(boxcox_result_bw.CT.percent.DSS$y)]
bw.CT.percent.DSS$Body_weight_transformed = (bw.CT.percent.DSS$Body_weight^lambdabw.CT.percent.DSS - 1) / lambdabw.CT.percent.DSS
bw.CT.percent.DSS_model_bc = lm(Body_weight_transformed ~ Group * Day, data = bw.CT.percent.DSS)
bw.CT.percent.DSS$residuals = resid(bw.CT.percent.DSS_model_bc)
bw.CT.percent.DSS_emm = emmeans(bw.CT.percent.DSS_model_bc, specs = pairwise ~ Group | Day)
summary(bw.CT.percent.DSS_emm, adjust = "tukey")
ggplot(data = bw.CT.percent.DSS_clean, 
              aes(x = Day, y = Body_weight)) + 
  annotate('rect', ymin = -Inf, ymax = Inf, xmin = -Inf, xmax = 34, fill = alpha('#F6E8C3',0.4))+
  annotate('rect', ymin = -Inf, ymax = Inf, xmin = 34, xmax = Inf, fill = alpha('#DEEBF7',0.4))+
  geom_smooth(
    aes(color = Group, fill = Group),  
    method = "loess",                  
    se = TRUE,                         
    alpha = 0.3                        
  )

#Extended Data Fig. 7c
ggplot(cl.CT)+
  stat_summary(aes(x=Group,y=Colon_length,color = Group),
               fun.max = function(x) mean(x) + sd(x) / sqrt(length(x)),
               fun.min = function(x) mean(x) - sd(x) / sqrt(length(x)),
               geom = "errorbar",width = 0.3,linewidth=0.8)+
  labs(y='Colon length (cm)',x='')
  
#Extended Data Fig. 7d
ggplot(mean.HE.CT)+
  geom_bar(aes(x=Group,y=mean,color=Group,fill=Group),
           position = position_dodge(0.8),stat = "identity",width=0.6,
           linewidth=1)+
  geom_errorbar(aes(x=Group,ymin=mean-se,ymax=mean+se,color=Group),
                position = position_dodge(0.8),stat = "identity",width=0.4,linewidth=1)+
  labs(y='Histopathological score',x='')

#Extended Data Fig. 7e
ggplot(mean.Adss.GE)+
  geom_bar(aes(x=Gene,y=mean,color=Group,fill=Group),
           position = position_dodge(0.8),stat = "identity",width=0.7,linewidth=1,)+
  geom_errorbar(aes(x=Gene,ymin=mean-se,ymax=mean+se,color=Group),
                position = position_dodge(0.8),stat = "identity",width=0.4,linewidth=1)+
  geom_jitter(data = Adss.GE,
              aes(x=Gene,y=power,fill=Group,color=Group),
              position=position_jitterdodge(jitter.width = 0,jitter.height = 0.1,dodge.width = 0.8),
              pch = 21,stroke=0.1,size=3)
			  
#Extended Data Fig. 7f
ggplot(summary_AMP.GE)+
  geom_rect(aes(xmin=as.numeric(factor(Group)) - 0.3,
                xmax = as.numeric(factor(Group)) + 0.3,
                ymax=Mean,ymin=10^-5,color=Group,fill=Group),
            position = position_dodge(0.8),stat = "identity",width=0.6,
            linewidth=1)+
  geom_errorbar(aes(x=Group,ymin=Mean-SEM,ymax=Mean+SEM,color=Group),
                position = position_dodge(0.8),stat = "identity",width=0.4,linewidth=1)+
  geom_jitter(data = AMP.GE,
              aes(x=Group,y=Normalized_Conc,fill=Group,color=Group),
              position=position_jitterdodge(jitter.width = 0,jitter.height = 0.1,dodge.width = 0.8),
              pch = 21,stroke=0.1,size=3)

#Extended Data Fig. 7g
qpcr.CT %>%
  group_by(Gene) %>%
  dunn_test(power ~ Group, p.adjust.method = "BH") %>%
  add_significance("p.adj")
  
ggplot(mean.qpcr.CT)+
  geom_bar(aes(x=Gene,y=mean,color=Group,fill=Group),
           position = position_dodge(0.8),stat = "identity",width=0.7,linewidth=1,)+
  geom_errorbar(aes(x=Gene,ymin=mean-se,ymax=mean+se,color=Group),
                position = position_dodge(0.8),stat = "identity",width=0.4,linewidth=1)+
  facet_grid2(facet~.,scales = "free",space="free_x",independent = 'x')+
  geom_jitter(data = qpcr.CT,
              aes(x=Gene,y=power,fill=Group,color=Group),
              position=position_jitterdodge(jitter.width = 0,jitter.height = 0.1,dodge.width = 0.8),
              pch = 21,stroke=0.1,size=3)

#Extended Data Fig. 7h
qpcr.GE %>%
  group_by(Gene) %>%
  dunn_test(power ~ Group, p.adjust.method = "BH") %>%
  add_significance("p.adj")
  
ggplot(mean.qpcr.GE)+
  geom_bar(aes(x=Gene,y=mean,color=Group,fill=Group),
           position = position_dodge(0.8),stat = "identity",width=0.7,linewidth=1,)+
  geom_errorbar(aes(x=Gene,ymin=mean-se,ymax=mean+se,color=Group),
                position = position_dodge(0.8),stat = "identity",width=0.4,linewidth=1)+
  facet_grid2(facet~.,scales = "free",space="free_x",independent = 'x')+
  geom_jitter(data = qpcr.GE,
              aes(x=Gene,y=power,fill=Group,color=Group),
              position=position_jitterdodge(jitter.width = 0,jitter.height = 0.1,dodge.width = 0.8),
              pch = 21,stroke=0.1,size=3)