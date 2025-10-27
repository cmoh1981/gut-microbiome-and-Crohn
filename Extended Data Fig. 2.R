#Extended Data Fig. 2a
ggtree(feature.tree, layout="rectangular", size=1, aes(color=group)) +
  geom_segment(data = info.feature.tree[which(info.feature.tree$isTip=='TRUE'),],
               aes(x=x+0.01,xend=Inf,y=y),linetype=3,linewidth=0.8)
			   
ggplot(lefse.feature,aes(x =Species,y=LDA,fill = EnrichedGroups,color=EnrichedGroups)) +
  scale_color_manual(values = c("#82491EFF","#FB6467FF")) +
  scale_fill_manual(values = alpha(c("#82491EFF","#FB6467FF"),0.5))+
  scale_y_continuous(expand = expansion(mult = c(0, 0.08)))+
  geom_bar(stat = 'identity',width = 0.7,position = position_dodge(0.7),linewidth=1)+  
  xlab('') + ylab('LDA SCORE') + coord_flip()
  
  
#Extended Data Fig. 2b
ggplot(Unweighted_degree, aes(x=facet, y=val, color=facet, fill = facet)) +
  geom_boxplot(width=0.45,position=position_dodge(width=1),size=0.75,outlier.shape = NA) + 
  geom_jitter(position=position_jitterdodge(jitter.width = 0.3,jitter.height = 0,dodge.width = 0.3)
              ,pch = 21,stroke=0.1,alpha = 0.5)
			  
#Extended Data Fig. 2c
ggplot(Weighted_degree, aes(x=facet, y=val, color=facet, fill = facet)) +
  geom_boxplot(width=0.45,position=position_dodge(width=1),size=0.75,outlier.shape = NA) + 
  geom_jitter(position=position_jitterdodge(jitter.width = 0.3,jitter.height = 0,dodge.width = 0.3)
              ,pch = 21,stroke=0.1,alpha = 0.5)
			  
#Extended Data Fig. 2d
ggplot(Unweighted_degree, aes(x=color, y=val, 
                                      color=color, fill = color)) +
  geom_boxplot(width=0.4,position=position_dodge(width=0.5),size=0.75) + 
  geom_jitter(position=position_jitterdodge(jitter.width = 0.3,jitter.height = 0,dodge.width = 0.3)) +
  facet_wrap2(~facet,scales='free')
  
#Extended Data Fig. 2e
ggplot(Weighted_degree, aes(x=color, y=val, 
                                     color=color, fill = color)) +
  geom_boxplot(width=0.4,position=position_dodge(width=0.5),size=0.75) + 
  geom_jitter(position=position_jitterdodge(jitter.width = 0.3,jitter.height = 0,dodge.width = 0.3)) +
  facet_wrap2(~facet,scales='free')
