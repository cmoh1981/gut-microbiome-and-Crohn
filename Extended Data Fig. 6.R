#Extended Data Fig. 6b
ggplot(Cs.colonization)+
  stat_summary(aes(x=Group,y=power,color = Group),
               fun.max = function(x) mean(x) + sd(x) / sqrt(length(x)),
               fun.min = function(x) mean(x) - sd(x) / sqrt(length(x)),
               geom = "errorbar",width = 0.3,linewidth=0.8)+
  labs(y='Relative DNA\ncontent of Cs',x='')+
  geom_segment(data=mean.Cs,
               aes(x=c(0.8,1.8),xend=c(1.2,2.2),y=mean,yend=mean,color=Group),linewidth=0.8)+
  geom_jitter(aes(x=Group,y=power,fill=Group,color=Group),
              position=position_jitterdodge(jitter.width = 0,jitter.height = 0.1,dodge.width = 0.5),
              pch = 21,stroke=0.7,size=4)

#Extended Data Fig. 6c
animal_FPKM_intrest %>%
  group_by(gene_name) %>%
  wilcox_test(count ~ Group) %>%
  add_significance("p")
  
ggplot(mean.FPKM[which(mean.FPKM$gene_name%in%gene.intrest[12:17]),])+
  geom_bar(aes(x=gene_name,y=mean,color=Group,fill=Group),
           position = position_dodge(0.8),stat = "identity",width=0.7,linewidth=1,)+
  geom_errorbar(aes(x=gene_name,ymin=mean-se,ymax=mean+se,color=Group),
                position = position_dodge(0.8),stat = "identity",width=0.4,linewidth=1)+
  labs(y='FPKM',x='',title = 'Cytokines')+
  geom_jitter(data = animal_FPKM_intrest[which(animal_FPKM_intrest$gene_name%in%gene.intrest[12:17]),],
              aes(x=gene_name,y=count,fill=Group,color=Group),
              position=position_jitterdodge(jitter.width = 0,jitter.height = 0.1,dodge.width = 0.8),
              pch = 21,stroke=0.1,size=3)

#Extended Data Fig. 6d
gplot(mean.FPKM[which(mean.FPKM$gene_name%in%gene.intrest[1:11]),])+
  geom_bar(aes(x=gene_name,y=mean,color=Group,fill=Group),
           position = position_dodge(0.8),stat = "identity",width=0.7,linewidth=1,)+
  geom_errorbar(aes(x=gene_name,ymin=mean-se,ymax=mean+se,color=Group),
                position = position_dodge(0.8),stat = "identity",width=0.4,linewidth=1)+
  labs(y='FPKM',x='',title = 'Chemokines')+
  geom_jitter(data = animal_FPKM_intrest[which(animal_FPKM_intrest$gene_name%in%gene.intrest[1:11]),],
              aes(x=gene_name,y=count,fill=Group,color=Group),
              position=position_jitterdodge(jitter.width = 0,jitter.height = 0.1,dodge.width = 0.8),
              pch = 21,stroke=0.1,size=3)

#Extended Data Fig. 6e
ggplot(mean.FPKM[which(mean.FPKM$gene_name%in%gene.intrest[18:22]),])+
  geom_bar(aes(x=gene_name,y=mean,color=Group,fill=Group),
           position = position_dodge(0.8),stat = "identity",width=0.7,linewidth=1,)+
  geom_errorbar(aes(x=gene_name,ymin=mean-se,ymax=mean+se,color=Group),
                position = position_dodge(0.8),stat = "identity",width=0.4,linewidth=1)+
  labs(y='FPKM',x='',title = 'Barrier functions')+
  geom_jitter(data = animal_FPKM_intrest[which(animal_FPKM_intrest$gene_name%in%gene.intrest[18:22]),],
              aes(x=gene_name,y=count,fill=Group,color=Group),
              position=position_jitterdodge(jitter.width = 0,jitter.height = 0.1,dodge.width = 0.8),
              pch = 21,stroke=0.1,size=3)

#Extended Data Fig. 6f
ggplot(mean.FPKM[which(mean.FPKM$gene_name%in%gene.intrest[23:28]),])+
  geom_bar(aes(x=gene_name,y=mean,color=Group,fill=Group),
           position = position_dodge(0.8),stat = "identity",width=0.7,linewidth=1,)+
  geom_errorbar(aes(x=gene_name,ymin=mean-se,ymax=mean+se,color=Group),
                position = position_dodge(0.8),stat = "identity",width=0.4,linewidth=1)+
  labs(y='FPKM',x='',title = 'Wnt signaling pathway')+
  geom_jitter(data = animal_FPKM_intrest[which(animal_FPKM_intrest$gene_name%in%gene.intrest[23:28]),],
              aes(x=gene_name,y=count,fill=Group,color=Group),
              position=position_jitterdodge(jitter.width = 0,jitter.height = 0.1,dodge.width = 0.8),
              pch = 21,stroke=0.1,size=3)

#Extended Data Fig. 6g
stat.ddCT = qpcr.table %>%
  group_by(Gene) %>%
  wilcox_test(power ~ Group) %>%
  add_significance('p') %>%
  add_xy_position(x = "Group")
  
  ggplot(mean.ddCT)+
  geom_bar(aes(x=Group,y=mean,color=Group,fill=Group),
           position = position_dodge(0.8),stat = "identity",width=0.7,linewidth=1)+
  geom_errorbar(aes(x=Group,ymin=mean-se,ymax=mean+se,color=Group),
                position = position_dodge(0.8),stat = "identity",width=0.4,linewidth=1)+
  facet_nested(.~Gene)+
  geom_jitter(data = qpcr,
              aes(x=Gene,y=power,fill=Group,color=Group),
              position=position_jitterdodge(jitter.width = 0,jitter.height = 0.1,dodge.width = 0.8),
              pch = 21,stroke=0.1,size=3)

#Extended Data Fig. 6h
stat.AMP_serum = AMP_serum %>%
  group_by(Purine) %>%
  wilcox_test(Conc ~ Group) %>%
  add_significance('p') %>%
  add_xy_position(x = "Group") 

mean.AMP_serum_postDSS = AMP_serum %>%
  group_by(Purine,Group) %>%
  get_summary_stats(Conc, type = "mean_se")

ggplot(data=AMP_serum)+
  geom_boxplot(aes(Group,Conc,color=Group,fill=Group),
               width=0.45,position=position_dodge(width=1),size=0.75,outlier.shape = NA) + 
  geom_jitter(aes(Group,Conc,color=Group,fill=Group),
              position=position_jitterdodge(jitter.width = 0,jitter.height = 0.2,dodge.width = 0.5),
              pch = 21,stroke=0.1,size=3) +
  facet_nested_wrap(~Purine,scales = "free",axes = "all",
                    nest_line = element_line(colour = "black"),
                    labeller = "label_value")

#Extended Data Fig. 6i
stat.ddCT = qpcr.table %>%
  group_by(Gene) %>%
  wilcox_test(power ~ Group) %>%
  add_significance('p') %>%
  add_xy_position(x = "Group")
  
ggplot(mean.AMP.ddCT.good[which(mean.AMP.ddCT.good$facet=='Cytokines'),])+
geom_bar(aes(x=Target.Name,y=mean,color=Group,fill=Group),
           position = position_dodge(0.8),stat = "identity",width=0.7,
           linewidth=1)+
geom_errorbar(aes(x=Target.Name,ymin=mean-se,ymax=mean+se,color=Group),
                position = position_dodge(0.8),stat = "identity",width=0.4,linewidth=1)+
geom_jitter(data = qpcr.AMP.ddCT.good[which(qpcr.AMP.ddCT.good$facet=='Cytokines'),],
              aes(x=Target.Name,y=power,fill=Group,color=Group),
              position=position_jitterdodge(jitter.width = 0,jitter.height = 0.1,dodge.width = 0.8),
              pch = 21,stroke=1,size=3)

#Extended Data Fig. 6j
ggplot(mean.AMP.ddCT.good[which(mean.AMP.ddCT.good$facet=='Barrier function'),])+
geom_bar(aes(x=Target.Name,y=mean,color=Group,fill=Group),
           position = position_dodge(0.8),stat = "identity",width=0.7,
           linewidth=1)+
geom_errorbar(aes(x=Target.Name,ymin=mean-se,ymax=mean+se,color=Group),
                position = position_dodge(0.8),stat = "identity",width=0.4,linewidth=1)+
geom_jitter(data = qpcr.AMP.ddCT.good[which(qpcr.AMP.ddCT.good$facet=='Barrier function'),],
              aes(x=Target.Name,y=power,fill=Group,color=Group),
              position=position_jitterdodge(jitter.width = 0,jitter.height = 0.1,dodge.width = 0.8),
              pch = 21,stroke=1,size=3)

#Extended Data Fig. 6k
ggplot(mean.AMP.ddCT.good[which(mean.AMP.ddCT.good$facet=='Wnt signaling pathway'),])+
geom_bar(aes(x=Target.Name,y=mean,color=Group,fill=Group),
           position = position_dodge(0.8),stat = "identity",width=0.7,
           linewidth=1)+
geom_errorbar(aes(x=Target.Name,ymin=mean-se,ymax=mean+se,color=Group),
                position = position_dodge(0.8),stat = "identity",width=0.4,linewidth=1)+
geom_jitter(data = qpcr.AMP.ddCT.good[which(qpcr.AMP.ddCT.good$facet=='Wnt signaling pathway'),],
              aes(x=Target.Name,y=power,fill=Group,color=Group),
              position=position_jitterdodge(jitter.width = 0,jitter.height = 0.1,dodge.width = 0.8),
              pch = 21,stroke=1,size=3)