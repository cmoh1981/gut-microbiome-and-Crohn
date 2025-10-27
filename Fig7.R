#Fig. 7b
dunn_test(bcat, Percent ~ Group, p.adjust.method = "BH") %>%
  add_significance("p.adj")%>%
  mutate(
    p_label = dplyr::if_else(
      p.adj < 0.0001, 
      paste0("p < ", format(0.0001, scientific = FALSE)), 
      paste0("p = ", ifelse(p.adj<0.0001, format(p.adj, scientific = TRUE, digits = 1), round(p.adj, 3)))
    )
  )
  
ggplot() +
  geom_bar(data=mean.bcat ,
           aes(x=Group,y=mean,color=Group,fill=Group),
           position = position_dodge(0.8),stat = "identity",width=0.5,
           linewidth=1)+
  geom_errorbar(data=mean.bcat ,
                aes(x=Group,ymin=mean-se,ymax=mean+se,color=Group),
                position = position_dodge(0.8),stat = "identity",width=0.35,linewidth=0.9)+
  geom_jitter(data=bcat,
              aes(x=Group,y=Percent,fill=Group,color=Group,shape=Group),
              position=position_jitterdodge(jitter.width = 0,jitter.height = 0.15,dodge.width = 0.5),
              stroke=0.1,size=4)

#Fig. 7d			  
dunn_test(ki67, Total_positive ~ Group, p.adjust.method = "BH") %>%
  add_significance("p.adj")%>%
  mutate(
    p_label = dplyr::if_else(
      p.adj < 0.0001, 
      paste0("p < ", format(0.0001, scientific = FALSE)), 
      paste0("p = ", ifelse(p.adj<0.0001, format(p.adj, scientific = TRUE, digits = 1), round(p.adj, 3)))
    )
  )
  
ggplot() +
  geom_bar(data=mean.ki67 ,
           aes(x=Group,y=mean,color=Group,fill=Group),
           position = position_dodge(0.8),stat = "identity",width=0.5,
           linewidth=1)+
  geom_errorbar(data=mean.ki67 ,
                aes(x=Group,ymin=mean-se,ymax=mean+se,color=Group),
                position = position_dodge(0.8),stat = "identity",width=0.35,linewidth=0.9)+
  geom_jitter(data=ki67,
              aes(x=Group,y=Total_positive,fill=Group,color=Group,shape=Group),
              position=position_jitterdodge(jitter.width = 0,jitter.height = 0.15,dodge.width = 0.5),
              stroke=0.1,size=4) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.08)))
  
#Fig. 7f
tukey_hsd(topfop, TOP.FOP ~ Group, p.adjust.method = "BH") %>%
  add_significance("p.adj")
  
ggplot() +
  geom_bar(data=mean.topfop ,
           aes(x=Group,y=mean,color=Group,fill=Group),
           position = position_dodge(0.8),stat = "identity",width=0.5,
           linewidth=1)+
  geom_errorbar(data=mean.topfop ,
                aes(x=Group,ymin=mean-se,ymax=mean+se,color=Group),
                position = position_dodge(0.8),stat = "identity",width=0.35,linewidth=0.9)+
  geom_jitter(data=topfop,
              aes(x=Group,y=TOP.FOP,fill=Group,color=Group,shape=Group),
              position=position_jitterdodge(jitter.width = 0,jitter.height = 0.15,dodge.width = 0.5),
              stroke=0.1,size=4)
  
#Fig. 7g 
boxcox_result = boxcox(Closure ~ Group * Time,data = scratch_Caco2_v2_filtered)
lambda = boxcox_result$x[which.max(boxcox_result$y)]
scratch_Caco2_v2_filtered$Closure_transformed = (scratch_Caco2_v2_filtered$Closure^lambda - 1) / lambda  
scratch_Caco2_v2_model_bc = lm(Closure_transformed ~ Group * Time, data = scratch_Caco2_v2_filtered)
scratch_Caco2_v2_filtered$residuals = resid(scratch_Caco2_v2_model_bc)
shapiro.test(scratch_Caco2_v2_filtered$residuals) 
car::leveneTest(residuals ~ interaction(Group, Time), data = scratch_Caco2_v2_filtered)
scratch_Caco2_v2_anova_result = anova(scratch_Caco2_v2_model_bc)
print(scratch_Caco2_v2_anova_result)
scratch_Caco2_v2_emm = emmeans(scratch_Caco2_v2_model_bc, specs = pairwise ~ Group | Time,at = list(Time= c(24, 48, 72)))
summary(scratch_Caco2_v2_emm, adjust = "tukey")

ggplot(summary_scratch_Caco2_v2_filtered, 
                                     aes(x = Time, y = Mean, 
                                         group = Group,fill = Group,color= Group)) +  
  geom_col_pattern(
    aes(pattern = Group,pattern_fill = Group,pattern_color= Group,
        pattern_size=Group,pattern_angle=Group,pattern_spacing=Group),
    position = position_dodge(0.9),
    width = 0.7,
    linewidth = 0.9
  ) +
  geom_jitter(data = scratch_Caco2_v2_filtered %>%
                dplyr::filter(
                  Time %in% c(24, 48, 72),
                  Group %in% c("Ctrl_DMSO","Ctrl_LGK974","Ctrl_XAV939",
                               "CS_DMSO","CS_LGK974","CS_XAV939",
                               "AMP_DMSO","AMP_LGK974","AMP_XAV939"),
                  Closure > 0
                )%>%
                mutate(
                  Group = factor(Group, levels = c("Ctrl_DMSO","Ctrl_LGK974","Ctrl_XAV939",
                                                   "CS_DMSO","CS_LGK974","CS_XAV939",
                                                   "AMP_DMSO","AMP_LGK974","AMP_XAV939")),
                  Time = factor(Time, levels = c(24, 48, 72))
                ),
    aes(x=Time,y=Closure,color=Group,shape = Group),fill='White',
    position=position_jitterdodge(jitter.width = 0,jitter.height = 0.1,dodge.width = 0.9),
    stroke=0.2,size=3)+
  geom_errorbar(
    aes(ymin = Mean - SEM, ymax = Mean + SEM),
    position = position_dodge(0.9),
    width = 0.5,
    linewidth = 0.9
  ) +
  geom_text(
    aes(y = (Mean + SEM) * 1.1, label = Significance),
    position = position_dodge(0.9),
    size = 5,angle = 90,hjust = 0.5, vjust = 0.5
  )
  
#Fig. 7h
boxcox_result = boxcox(EdU_Percent ~ Group,data = Caco2_EdU)
lambda = boxcox_result$x[which.max(boxcox_result$y)]
Caco2_EdU$EdU_Percent_transformed = (Caco2_EdU$EdU_Percent^lambda - 1) / lambda  
Caco2_EdU_model_bc = lm(EdU_Percent_transformed ~ Group, data = Caco2_EdU)
Caco2_EdU$residuals = resid(Caco2_EdU_model_bc)
shapiro.test(Caco2_EdU$residuals)  
car::leveneTest(residuals ~ Group, data = Caco2_EdU)
Caco2_EdU_anova_result = anova(Caco2_EdU_model_bc)
print(Caco2_EdU_anova_result)
Caco2_EdU_emm = emmeans(Caco2_EdU_model_bc, specs = pairwise ~ Group)
summary(Caco2_EdU_emm, adjust = "tukey")

ggplot(summary_Caco2_EdU, 
                     aes(x = Group, y = Mean, 
                         group = Group,fill = Group,color= Group)) + 
  geom_col_pattern(
    aes(pattern = Group,pattern_fill = Group,pattern_color= Group,
        pattern_size=Group,pattern_angle=Group,pattern_spacing=Group),
    position = position_dodge(0.9),
    width = 0.7,
    linewidth = 0.9
  ) +
  geom_jitter(data = Caco2_EdU %>%
                group_by(Group,Treatment,Drug) %>%  
                mutate(
                  Group = factor(Group,levels =  c("Ctrl_DMSO","Ctrl_LGK974","Ctrl_XAV939",
                                                   "CS_DMSO","CS_LGK974","CS_XAV939",
                                                   "AMP_DMSO","AMP_LGK974","AMP_XAV939")),
                  Treatment = factor(Treatment,levels = c('Ctrl','CS','AMP')),
                  Drug = factor(Drug,levels = c('DMSO','LGK974','XAV939'))
                ),
              aes(x=Group,y=EdU_Percent,color=Group,shape = Group),fill='White',
              position=position_jitterdodge(jitter.width = 0,jitter.height = 0.1,dodge.width = 0.9),
              stroke=0.2,size=3)+
  geom_errorbar(
    aes(ymin = Mean - SEM, ymax = Mean + SEM),
    position = position_dodge(0.9),
    width = 0.5,
    linewidth = 0.9
  ) +
  geom_text(
    aes(y = (Mean + SEM) + 3, label = Significance),
    position = position_dodge(0.9),
    size = 5,angle = 90,hjust = 0.5, vjust = 0.5
  ) 