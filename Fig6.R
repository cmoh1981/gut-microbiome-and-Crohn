#Fig. 6a
ggplot(go_enrich_sig)+
  geom_point(aes(reorder(GO_Term,ZScore),ZScore,size=Rich.Factor,fill=-log10(Q.value)),
             pch = 21,stroke=0.1)

#Fig. 6e		 
dunn_test(Multi_IF, CLDN1 ~ Group, p.adjust.method = "BH") %>%
  add_significance("p.adj")%>%
  mutate(
    p_label = dplyr::if_else(
      p.adj < 0.0001, 
      paste0("p < ", format(0.0001, scientific = FALSE)), 
      paste0("p = ", ifelse(p.adj<0.0001, format(p.adj, scientific = TRUE, digits = 1), round(p.adj, 3)))
    )
  )
  
ggplot(mean.IF.CLDN1)+
  geom_bar(aes(x=Group,y=mean,color=Group,fill=Group),
           position = position_dodge(0.8),stat = "identity",width=0.6,
           linewidth=1)+
  geom_errorbar(aes(x=Group,ymin=mean-se,ymax=mean+se,color=Group),
                position = position_dodge(0.8),stat = "identity",width=0.4,linewidth=1)+
  labs(y='CLDN1 area per field (%)',x='')+
  geom_jitter(data = Multi_IF,
              aes(x=Group,y=CLDN1,fill=Group,color=Group,shape = Group),
              position=position_jitterdodge(jitter.width = 0,jitter.height = 0.2,dodge.width = 0.8),
              stroke=0.1,size=4) 
			  
dunn_test(Multi_IF, ZO1 ~ Group, p.adjust.method = "BH") %>%
  add_significance("p.adj")%>%
  mutate(
    p_label = dplyr::if_else(
      p.adj < 0.0001, 
      paste0("p < ", format(0.0001, scientific = FALSE)), 
      paste0("p = ", ifelse(p.adj<0.0001, format(p.adj, scientific = TRUE, digits = 1), round(p.adj, 3)))
    )
  )
  
ggplot(mean.IF.ZO1)+
  geom_bar(aes(x=Group,y=mean,color=Group,fill=Group),
           position = position_dodge(0.8),stat = "identity",width=0.6,
           linewidth=1)+
  geom_errorbar(aes(x=Group,ymin=mean-se,ymax=mean+se,color=Group),
                position = position_dodge(0.8),stat = "identity",width=0.4,linewidth=1)+
  labs(y='ZO1 area per field (%)',x='')+
  geom_jitter(data = Multi_IF,
              aes(x=Group,y=ZO1,fill=Group,color=Group,shape = Group),
              position=position_jitterdodge(jitter.width = 0,jitter.height = 0.2,dodge.width = 0.8),
              stroke=0.1,size=4) 
			  
dunn_test(Multi_IF, OCLN ~ Group, p.adjust.method = "BH") %>%
  add_significance("p.adj")%>%
  mutate(
    p_label = dplyr::if_else(
      p.adj < 0.0001, 
      paste0("p < ", format(0.0001, scientific = FALSE)), 
      paste0("p = ", ifelse(p.adj<0.0001, format(p.adj, scientific = TRUE, digits = 1), round(p.adj, 3)))
    )
  )
  
ggplot(mean.IF.OCLN)+
  geom_bar(aes(x=Group,y=mean,color=Group,fill=Group),
           position = position_dodge(0.8),stat = "identity",width=0.6,
           linewidth=1)+
  geom_errorbar(aes(x=Group,ymin=mean-se,ymax=mean+se,color=Group),
                position = position_dodge(0.8),stat = "identity",width=0.4,linewidth=1)+
  labs(y='OCLN area per field (%)',x='')+
  geom_jitter(data = Multi_IF,
              aes(x=Group,y=OCLN,fill=Group,color=Group,shape = Group),
              position=position_jitterdodge(jitter.width = 0,jitter.height = 0.2,dodge.width = 0.8),
              stroke=0.1,size=4) 
			  
			  
#Fig. 6f
boxcox_result = boxcox(TEER ~ Group * Day, data = TEER)
lambda = boxcox_result$x[which.max(boxcox_result$y)]
TEER$TEER_transformed = (TEER$TEER^lambda - 1) / lambda 
model_bc = lm(TEER_transformed ~ Group * Day, data = TEER)
TEER$residuals = resid(model_bc)
shapiro.test(TEER$residuals) 
car::leveneTest(residuals ~ interaction(Group, Day), data = TEER)
anova_result = anova(model_bc)
print(anova_result)
emm = emmeans(model_bc, specs = pairwise ~ Group | Day)
summary(emm, adjust = "tukey")
contrast_interaction <- contrast(emm, interaction = TRUE)
summary(contrast_interaction)
emm_day = emmeans(model_bc, specs = pairwise ~ Group | Day))
summary(emm_day, adjust = "tukey")
contrast_interaction_day <- contrast(emm_day, interaction = TRUE)
summary(contrast_interaction_day)

ggplot() + 
  geom_smooth(data = TEER,
    aes(x = Day, y = TEER,color = Group, fill = Group),  
    method = "loess",                
    se = TRUE,                       
    alpha = 0.3              
  ) +
  geom_jitter(data = TEER,
              aes(x = Day, y = TEER,color = Group, fill = Group, shape=Group),
              position=position_jitterdodge(jitter.width = 0,jitter.height = 0.1,dodge.width = 0.5),
              stroke=0.1,size=4)
			  
#Fig. 6g
boxcox_result = boxcox(TEER ~ Group * Time, data = Ca_switch)
lambda = boxcox_result$x[which.max(boxcox_result$y)]
Ca_switch$TEER_transformed = (Ca_switch$TEER^lambda - 1) / lambda  
model_bc = lm(TEER_transformed ~ Group * Time, data = Ca_switch)
Ca_switch$residuals = resid(model_bc)
shapiro.test(TEER$residuals) 
car::leveneTest(residuals ~ interaction(Group, Day), data = TEER)
anova_result = anova(model_bc)
print(anova_result)
emm = emmeans(model_bc, specs = pairwise ~ Group | Time)
summary(emm, adjust = "tukey")
contrast_interaction <- contrast(emm, interaction = TRUE)
summary(contrast_interaction)
emm_day = emmeans(model_bc, specs = pairwise ~ Group | Time,at = list(Day = c(0.000,0.083,0.500,1.000,2.000,4.000,6.000,12.000)))
summary(emm_day, adjust = "tukey")
contrast_interaction_day <- contrast(emm_day, interaction = TRUE)
summary(contrast_interaction_day)

ggplot(data = mean.Ca_switch, aes(x = Time, y = mean, color=Group, shape=Group)) + 
  annotate('rect', ymin = -Inf, ymax = Inf, xmin = -Inf, xmax = 0.083, fill = alpha('#F6E8C3',0.4))+
  geom_errorbar(data = mean.Ca_switch, aes(x = Time, y = mean, color=Group, shape=Group),
                aes(ymin = mean-sd,ymax = mean+sd),width = 0.15,linewidth=0.7)+
  geom_line(data = mean.Ca_switch, aes(x = Time, y = mean, color=Group, shape=Group),
            linewidth=1)


#Fig. 6h		  
boxcox_result = boxcox(Closure ~ Group * Time,data = scratch_Caco2_v1_filtered)
lambda = boxcox_result$x[which.max(boxcox_result$y)]
scratch_Caco2_v1_filtered$Closure_transformed = (scratch_Caco2_v1_filtered$Closure^lambda - 1) / lambda  
scratch_Caco2_v1_model_bc = lm(Closure_transformed ~ Group * Time, data = scratch_Caco2_v1_filtered)
scratch_Caco2_v1_filtered$residuals = resid(scratch_Caco2_v1_model_bc)
shapiro.test(scratch_Caco2_v1_filtered$residuals) 
car::leveneTest(residuals ~ interaction(Group, Time), data = scratch_Caco2_v1_filtered)
scratch_Caco2_v1_anova_result = anova(scratch_Caco2_v1_model_bc)
print(scratch_Caco2_v1_anova_result)
scratch_Caco2_v1_emm = emmeans(scratch_Caco2_v1_model_bc, specs = pairwise ~ Group | Time,at = list(Time= c(24, 48, 72)))
summary(scratch_Caco2_v1_emm, adjust = "tukey")
 ggplot(summary_scratch_Caco2_v1, 
       aes(x = Time, y = Mean, fill = Group,colour = Group, group = Group)) + 
  geom_col(
    position = position_dodge(0.8),
    width = 0.7,
    linewidth = 0.9
  ) +
  geom_errorbar(
    aes(ymin = Mean - SEM, ymax = Mean + SEM),
    position = position_dodge(0.8),
    width = 0.5,
    linewidth = 0.9
  ) +
  geom_jitter(data = scratch_Caco2_v1 %>% dplyr::filter(Time %in% c(24, 48, 72)) %>% mutate(
    Group = factor(Group, levels = c("Ctrl", "CS", "AMP")),
    Time = factor(Time, levels = c(24, 48, 72))),
    aes(x=Time,y=Closure,color=Group,shape=Group,fill=Group),
              position=position_jitterdodge(jitter.width = 0,jitter.height = 0.1,dodge.width = 0.8),
              stroke=0.1,size=3)