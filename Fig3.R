#Fig. 3a
ggplot(ROC_data, aes(x=fpr, y=tpr, group=kfold,linewidth=kfold)) + 
  geom_step(aes(color=kfold),direction="vh") + 
  geom_segment(aes(x = 0, y = 0, xend = 1, yend = 1), colour = "black",linewidth = 1,linetype = 2)+
  scale_linewidth_manual(values = c(rep(0.6,5),1),
                         name=NULL,
                         labels=c(paste0('ROC fold ',0:4,' (AUC = ',round(AUC_data$RF.AUC,3),')'),
                                  paste0('ROC mean (AUC = ',round(AUC.mean$mean,3),' ± ',round(AUC.mean$sd,3),')')))+
  scale_color_manual(values = c(alpha(paletteer_c("grDevices::Viridis", 5),0.5),'#B70F1B'),
                     name=NULL,
                     labels=c(paste0('ROC fold ',0:4,' (AUC = ',round(AUC_data$RF.AUC,3),')'),
                              paste0('ROC mean (AUC = ',round(AUC.mean$mean,3),' ± ',round(AUC.mean$sd,3),')')))
							  
#Fig. 3b
ggplot(ROC_data, aes(x=fpr, y=tpr, group=kfold,linewidth=kfold)) + 
  geom_step(aes(x=fpr, y=uppertpr),color='grey',direction="vh",linewidth = 0.7,linetype = 2)+
  geom_step(aes(x=fpr, y=lowertpr),color='grey',direction="vh",linewidth = 0.7,linetype = 2)+
  geom_step(aes(color=kfold),direction="vh") + 
  geom_segment(aes(x = 0, y = 0, xend = 1, yend = 1), colour = "black",linewidth = 1,linetype = 2)+
  scale_linewidth_manual(values = c(1),
                         name=NULL,
                         labels=paste0('AUC = ',round(roc$AUC,4),'\n',
                                       '(95% CI ',round(auc95[["lower"]],4),' ~ ',round(auc95[["upper"]],4),')'))+
  scale_color_manual(values = c('#B70F1B'),
                     name=NULL,
                     labels=paste0('AUC = ',round(roc$AUC,4),'\n',
                                     '(95% CI ',round(auc95[["lower"]],4),' ~ ',round(auc95[["upper"]],4),')'))
							  
#Fig. 3c
ggplot(ROC_data, aes(x=fpr, y=tpr, group=kfold,linewidth=kfold)) + 
  geom_step(aes(x=fpr, y=uppertpr),color='grey',direction="vh",linewidth = 0.7,linetype = 2)+
  geom_step(aes(x=fpr, y=lowertpr),color='grey',direction="vh",linewidth = 0.7,linetype = 2)+
  geom_step(aes(color=kfold),direction="vh") + 
  geom_segment(aes(x = 0, y = 0, xend = 1, yend = 1), colour = "black",linewidth = 1,linetype = 2)+
  scale_linewidth_manual(values = c(1),
                         name=NULL,
                         labels=paste0('AUC = ',round(roc$AUC,4),'\n',
                                       '(95% CI ',round(auc95[["lower"]],4),' ~ ',round(auc95[["upper"]],4),')'))+
  scale_color_manual(values = c('#B70F1B'),
                     name=NULL,
                     labels=paste0('AUC = ',round(roc$AUC,4),'\n',
                                     '(95% CI ',round(auc95[["lower"]],4),' ~ ',round(auc95[["upper"]],4),')'))
							  
#Fig. 3d
ggplot(maas.importance,aes(x = Taxon, y = MeanDecreaseAccuracy))+
  geom_bar(aes(fill = value),stat = "identity",width = 0.1)+
  geom_point(aes(fill = value,color = value),size = 4)+
  theme_bw() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.08)))+
  scale_x_discrete(position = "top")+
  scale_fill_manual(values = ggplot2::alpha(c('#B70F1B',"#616C77") ,0.5))+ 
  scale_color_manual(values = c('#B70F1B',"black"))+
  labs(x = "", y = "Mean decrease accuracy (%)")

#Fig. 3e
ggplot(maas.importance,aes(x = Taxon,y=coef,fill = value,color = value)) +
  geom_bar(stat = 'identity',width = 0.6,position = position_dodge(0.7))+
  geom_text(aes(x = Taxon, y = label.pos,label = label ),data = maas.importance,size=3,angle = 90) +
  scale_fill_manual(values = ggplot2::alpha(c('#B70F1B',"#616C77") ,0.3))+ 
  geom_hline(yintercept = 0, linetype = "dashed", color = "black") +
  scale_color_manual(values = c('#B70F1B',"black"))+
  scale_y_continuous(limits = c(-4,4),breaks=seq(-4, 4, 2))+
  scale_x_discrete(position = "top")+
  xlab('') + ylab('Linear regression coefficient')

#Fig. 3f
ggplot(level.imp[-which(level.imp$Cohort=='Validation\ncohort'),],
               aes(x = interaction(Disease, Cohort), y = Taxon, fill=relative_abundance))+
  geom_tile(color = "white") + 
  theme_bw() +
  labs(x = "", y = "")+
  scale_x_discrete(guide = "axis_nested")+
  scale_fill_gradientn(colors = paletteer_c("ggthemes::Brown", 30), space = "Lab", 
                       name="asin(sqrt(Rel.abundance))",
                       guide = guide_colorbar(ticks = FALSE,title.position = "top",title.hjust=0.5,barheight = 10))+
  facet_nested(.~Cohort,scales = 'free_x',space = 'free',
               strip = strip_split(background_x = element_blank(),
                                   text_x = element_blank()))

#Fig. 3g
plot(euler(venn.importance, shape = "circle"),
             list(fill = c("#39a044","#bebcbc", "#002a68"), alpha = 0.8),
             quantities = list(type = "counts", cex=2, col = c("black","white")),  
             legend = list(side = "bottom"))

#Fig. 3h
ggplot(Spearman,aes(x = Taxon, y = Cohort, fill=rho))+
  geom_tile(color = "grey") + 
  geom_text(aes(label = Label),size=3,angle=90) +
  theme_bw() +
  labs(x = "", y = "")+
  facet_nested(group~.,scales = 'free_y',space = 'free',
               strip = strip_themed(background_y = element_blank(),text_y=element_blank()))+
  scale_fill_stepsn(colors = c("#073060","#1E66AD","#4793C2","#90C5DD","#CFE5F0","#F6F7F6",
                               "#FBDCC6","#F6A683","#D55F4C","#B3182B","#68001F"),n.breaks = 11,
                    limit = c(-0.9,0.9), space = "Lab", 
                    name="Spearman rho",
                    guide = guide_colorbar(title.position = "top",ticks = FALSE,title.hjust=0.5,barwidth = 10))