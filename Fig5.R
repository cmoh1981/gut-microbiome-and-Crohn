#Fig. 5e
shapiro.test(bw.percent.DSS[which(bw.percent.DSS$Group=='PBS'),'Body_weight']) 
shapiro.test(bw.percent.DSS[which(bw.percent.DSS$Group=='C.sphaerospermum'),'Body_weight'])
bartlett.test(Body_weight ~ Group, data = bw.percent.DSS)
bartlett.test(Body_weight ~ Day, data = bw.percent.DSS)
boxcox_result_bw.percent.DSS = boxcox(Body_weight ~ Group * Day,data = bw.percent.DSS)
lambdabw.percent.DSS = boxcox_result_bw.percent.DSS$x[which.max(boxcox_result_bw.percent.DSS$y)]
bw.percent.DSS$Body_weight_transformed = (bw.percent.DSS$Body_weight^lambdabw.percent.DSS - 1) / lambdabw.percent.DSS
bw.percent.DSS_model_bc = lm(Body_weight_transformed ~ Group * Day, data = bw.percent.DSS)
bw.percent.DSS$residuals = resid(bw.percent.DSS_model_bc)
bw.percent.DSS_emm = emmeans(bw.percent.DSS_model_bc, specs = pairwise ~ Group | Day)
summary(bw.percent.DSS_emm, adjust = "tukey")
ggplot(data = bw.percent.DSS_clean, 
              aes(x = Day, y = Body_weight)) + 
  annotate('rect', ymin = -Inf, ymax = Inf, xmin = -Inf, xmax = 34, fill = alpha('#F6E8C3',0.4))+
  annotate('rect', ymin = -Inf, ymax = Inf, xmin = 34, xmax = Inf, fill = alpha('#DEEBF7',0.4))+
  geom_smooth(
    aes(color = Group, fill = Group),  
    method = "loess",                  
    se = TRUE,                         
    alpha = 0.3                        
  )

#Fig. 5f
ggplot(cl)+
  stat_summary(aes(x=Group,y=Colon_length,color = Group),
               fun.max = function(x) mean(x) + sd(x) / sqrt(length(x)),
               fun.min = function(x) mean(x) - sd(x) / sqrt(length(x)),
               geom = "errorbar",width = 0.3,linewidth=0.8)+
  labs(y='Colon length (cm)',x='')

#Fig. 5g
ggplot(mean.HE)+
  geom_bar(aes(x=Group,y=mean,color=Group,fill=Group),
           position = position_dodge(0.8),stat = "identity",width=0.6,
           linewidth=1)+
  geom_errorbar(aes(x=Group,ymin=mean-se,ymax=mean+se,color=Group),
                position = position_dodge(0.8),stat = "identity",width=0.4,linewidth=1)+
  labs(y='Histopathological score',x='')

#Fig. 5i
shapiro.test(bw.AMP.percent.DSS[which(bw.AMP.percent.DSS$Group=='PBS'),'Body_weight']) 
shapiro.test(bw.AMP.percent.DSS[which(bw.AMP.percent.DSS$Group=='C.sphaerospermum'),'Body_weight'])
bartlett.test(Body_weight ~ Group, data = bw.AMP.percent.DSS)
bartlett.test(Body_weight ~ Day, data = bw.AMP.percent.DSS)
boxcox_result_bw.AMP.percent.DSS = boxcox(Body_weight ~ Group * Day,data = bw.AMP.percent.DSS)
lambdabw.AMP.percent.DSS = boxcox_result_bw.AMP.percent.DSS$x[which.max(boxcox_result_bw.AMP.percent.DSS$y)]
bw.AMP.percent.DSS$Body_weight_transformed = (bw.AMP.percent.DSS$Body_weight^lambdabw.AMP.percent.DSS - 1) / lambdabw.AMP.percent.DSS
bw.AMP.percent.DSS_model_bc = lm(Body_weight_transformed ~ Group * Day, data = bw.AMP.percent.DSS)
bw.AMP.percent.DSS$residuals = resid(bw.AMP.percent.DSS_model_bc)
bw.AMP.percent.DSS_emm = emmeans(bw.AMP.percent.DSS_model_bc, specs = pairwise ~ Group | Day)
summary(bw.AMP.percent.DSS_emm, adjust = "tukey")
ggplot(data = bw.AMP.percent.DSS_clean, 
              aes(x = Day, y = Body_weight)) + 
  annotate('rect', ymin = -Inf, ymax = Inf, xmin = -Inf, xmax = 34, fill = alpha('#F6E8C3',0.4))+
  annotate('rect', ymin = -Inf, ymax = Inf, xmin = 34, xmax = Inf, fill = alpha('#DEEBF7',0.4))+
  geom_smooth(
    aes(color = Group, fill = Group),  
    method = "loess",                  
    se = TRUE,                         
    alpha = 0.3                        
  )

#Fig. 5j
ggplot(cl.AMP)+
  stat_summary(aes(x=Group,y=Colon_length,color = Group),
               fun.max = function(x) mean(x) + sd(x) / sqrt(length(x)),
               fun.min = function(x) mean(x) - sd(x) / sqrt(length(x)),
               geom = "errorbar",width = 0.3,linewidth=0.8)+
  labs(y='Colon length (cm)',x='')

#Fig. 5k
ggplot(mean.HE.AMP)+
  geom_bar(aes(x=Group,y=mean,color=Group,fill=Group),
           position = position_dodge(0.8),stat = "identity",width=0.6,
           linewidth=1)+
  geom_errorbar(aes(x=Group,ymin=mean-se,ymax=mean+se,color=Group),
                position = position_dodge(0.8),stat = "identity",width=0.4,linewidth=1)+
  labs(y='Histopathological score',x='')

#Fig. 5m
shapiro.test(bw.GE.percent.DSS[which(bw.GE.percent.DSS$Group=='PBS'),'Body_weight']) 
shapiro.test(bw.GE.percent.DSS[which(bw.GE.percent.DSS$Group=='C.sphaerospermum'),'Body_weight'])
bartlett.test(Body_weight ~ Group, data = bw.GE.percent.DSS)
bartlett.test(Body_weight ~ Day, data = bw.GE.percent.DSS)
boxcox_result_bw.GE.percent.DSS = boxcox(Body_weight ~ Group * Day,data = bw.GE.percent.DSS)
lambdabw.GE.percent.DSS = boxcox_result_bw.GE.percent.DSS$x[which.max(boxcox_result_bw.GE.percent.DSS$y)]
bw.GE.percent.DSS$Body_weight_transformed = (bw.GE.percent.DSS$Body_weight^lambdabw.GE.percent.DSS - 1) / lambdabw.GE.percent.DSS
bw.GE.percent.DSS_model_bc = lm(Body_weight_transformed ~ Group * Day, data = bw.GE.percent.DSS)
bw.GE.percent.DSS$residuals = resid(bw.GE.percent.DSS_model_bc)
bw.GE.percent.DSS_emm = emmeans(bw.GE.percent.DSS_model_bc, specs = pairwise ~ Group | Day)
summary(bw.GE.percent.DSS_emm, adjust = "tukey")
ggplot(data = bw.GE.percent.DSS_clean, 
              aes(x = Day, y = Body_weight)) + 
  annotate('rect', ymin = -Inf, ymax = Inf, xmin = -Inf, xmax = 34, fill = alpha('#F6E8C3',0.4))+
  annotate('rect', ymin = -Inf, ymax = Inf, xmin = 34, xmax = Inf, fill = alpha('#DEEBF7',0.4))+
  geom_smooth(
    aes(color = Group, fill = Group),  
    method = "loess",                  
    se = TRUE,                         
    alpha = 0.3                        
  )

#Fig. 5n
ggplot(cl.GE)+
  stat_summary(aes(x=Group,y=Colon_length,color = Group),
               fun.max = function(x) mean(x) + sd(x) / sqrt(length(x)),
               fun.min = function(x) mean(x) - sd(x) / sqrt(length(x)),
               geom = "errorbar",width = 0.3,linewidth=0.8)+
  labs(y='Colon length (cm)',x='')

#Fig. 5o
ggplot(mean.HE.GE)+
  geom_bar(aes(x=Group,y=mean,color=Group,fill=Group),
           position = position_dodge(0.8),stat = "identity",width=0.6,
           linewidth=1)+
  geom_errorbar(aes(x=Group,ymin=mean-se,ymax=mean+se,color=Group),
                position = position_dodge(0.8),stat = "identity",width=0.4,linewidth=1)+
  labs(y='Histopathological score',x='')