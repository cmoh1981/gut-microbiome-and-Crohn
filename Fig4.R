#Fig. 4a
ggplot()+
    geom_point(data = maas.fun,aes(association,-log10(qval),color=value,fill=value),
               size=3,pch = 21,stroke=0.3)+
    geom_hline(yintercept = -log10(qval), linetype = "dashed", color = "grey") +
    geom_vline(xintercept = c(-association, association), linetype = "dashed", color = "grey")
	
#Fig. 4b
ggplot(prop.maas.fun, aes(x="", y=Proportion, fill=rownames(prop.maas.fun),color=rownames(prop.maas.fun))) +
    geom_bar(stat="identity", linewidth=1) +
    theme_void()
	
#Fig. 4c
ggplot(fun.heat,aes(x = interaction(disease, region), y = full, fill=relative_abundance))+
    geom_tile(color = "white")
	
ggplot(fun.heat.cat,aes(x=x,y=full,fill=value))+
    facet_nested(disease~facet,scales = 'free',space = 'free',
                 strip = strip_split(background_y = element_blank(),text_y = element_blank()))+
    geom_tile(color = ifelse(fun.heat.cat$value=='HC',"black",
                             ifelse(fun.heat.cat$value=='CD','#B70F1B',"white"))) + 
    theme_void()

#Fig. 4d
ggplot(metabolomics_kegg[which(-log10(metabolomics_kegg$FDR)>3&metabolomics_kegg$Hits>=3),])+
    geom_point(aes(reorder(full_name,-log10(FDR)),-log10(FDR),size=Hits,fill=Hit_Ratio),
               pch = 21,stroke=0.1)

#Fig. 4e
plot(euler(venn.kegg, shape = "circle"),
               list(fill = c('#00467D','#A94322'), alpha = 0.6),
               quantities = list(type = "counts", cex=2),  
               legend = list(side = "bottom"))

#Fig. 4f
ggplot()+
    geom_point(data = LCMS.FC,aes(log2(Foldchange),-log10(p),color=group,fill=group),
               size=2,pch = 21,stroke=0.2)+
    geom_point(data = purine,aes(log2(Foldchange),-log10(p)),
               size=2.4,pch = 21,stroke=1,color='white',fill='#2C5985',alpha=0.8)+
    geom_point(data = purine,aes(log2(Foldchange),-log10(p)),
               size=2,pch = 21,stroke=1,color='#2C5985',fill='#2C5985',alpha=0)+
    geom_text_repel(aes(log2(Foldchange),-log10(p),label=Compounds),data=purine.sig,
                    size = 3,min.segment.length = 0,max.overlaps=100,color='#2C5985')+
    geom_hline(yintercept = -log10(0.05), linetype = "dashed", color = "black") +
    geom_vline(xintercept = c(-1, 1), linetype = "dashed", color = "black")

#Fig. 4g
ggplot(AMPIMP.cor) +
    geom_point(aes(x=Cladosporium_sphaerospermum, y=`Adenosine 5'-Monophosphate`,color=CD_HC,fill=CD_HC),
               size=3,pch = 21,stroke=0.1) + 
    geom_smooth(aes(x=Cladosporium_sphaerospermum, y=`Adenosine 5'-Monophosphate`) , linewidth = 2, 
                method = "lm", se=TRUE, color="#244B7A",fill="#558ebd", formula = y ~ x)

#Fig. 4h
ggplot(AMPIMP.cor) +
    geom_point(aes(x=Cladosporium_sphaerospermum, y=`Inosine 5'-monophosphate`,color=CD_HC,fill=CD_HC),
               size=3,pch = 21,stroke=0.1) + 
    geom_smooth(aes(x=Cladosporium_sphaerospermum, y=`Inosine 5'-monophosphate`) , linewidth = 2, 
                method = "lm", se=TRUE, color="#244B7A",fill="#558ebd", formula = y ~ x)

#Fig. 4i
ggcirclize(genome,
                   aes(start = -90,end = 250,chr = scaffold,gstart = start,gend = end,clock.wise = T)) +
  geom_trackgenomicrect(aes(fill = type,r0 = 0.9,r1 = 1.03),
                        add.yaxis = F,add.xaxis = F,
                        chrom_data = scaffold_info,color = NA)+
  scale_fill_manual(values = c('#0E0D8D','white')) +
  new_scale_fill() +

  geom_trackgenomicline(aes(r0 = 0.75,r1 = 0.88,value = GC_content),
                        strip.label = F,add.yaxis = F,add.xaxis = F,
                        chrom_data = scaffold_info)+
  new_scale_fill() +
  
  geom_trackgenomicarea(aes(r0 = 0.65,r1 = 0.73,value = GC_skew_positive),
                        strip.label = F,add.yaxis = F,add.xaxis = F,color='#069F01',fill='#069F01',
                        chrom_data = scaffold_info)+
  geom_trackgenomicarea(aes(r0 = 0.58,r1 = 0.66,value = GC_skew_negetive),
                        strip.label = F,add.yaxis = F,add.xaxis = F,color='#95089E',fill='#95089E',
                        chrom_data = scaffold_info) 


#Fig. 4k
ggplot(chrom_AMP,aes(x=rt, y=int_mean)) + 
  geom_ribbon(aes(ymin = int_lower, ymax = int_upper, fill = group))+
  geom_line(aes(color=group),linewidth=0.8)+
  geom_hline(yintercept = 0, linetype = "dashed", color = "black") +
  geom_vline(xintercept = 5.78, linetype = "dashed", color = "black") 

#Fig. 4l
ggplot(chrom_IMP,aes(x=rt, y=int_mean)) + 
  geom_ribbon(aes(ymin = int_lower, ymax = int_upper, fill = group))+
  geom_line(aes(color=group),linewidth=0.8)+
  geom_hline(yintercept = 0, linetype = "dashed", color = "black") +
  geom_vline(xintercept = 6.18, linetype = "dashed", color = "black")

#Fig. 4m
ggtree(AMP.tree, layout="rectangular", linewidth=0.8,branch.length = "none") +
  theme_tree2()+
  theme(legend.position = "none")
  
  boxcox_result_AMP = boxcox(Normalized_Conc ~ Species,data = AMP.Multi)
lambdaAMP = boxcox_result_AMP$x[which.max(boxcox_result_AMP$y)]
AMP.Multi$RLU_transformed = (AMP.Multi$Normalized_Conc^lambdaAMP - 1) / lambdaAMP  # 应用Box-Cox变换
AMP.Multi_model_bc = lm(RLU_transformed ~ Species, data = AMP.Multi)
AMP.Multi$residuals = resid(AMP.Multi_model_bc)

shapiro.test(AMP.Multi$residuals) 

car::leveneTest(residuals ~ Species, data = AMP.Multi)

AMP.Multi_anova_result = anova(AMP.Multi_model_bc)
print(AMP.Multi_anova_result)

AMP.Multi_emm = emmeans(AMP.Multi_model_bc, specs = pairwise ~ Species)
summary(AMP.Multi_emm, adjust = "tukey")

AMP.Multi_cld <- cld(
  AMP.Multi_emm,
  adjust = "tukey",
  Letters = letters,
  alpha = 0.05,
  sort = FALSE
)

AMP.Multi_cld <- as.data.frame(AMP.Multi_cld) %>%
  dplyr::select(Species, .group) %>%
  rename(Significance = .group)

summary_AMP.Multi <- left_join(
  summary_AMP.Multi,
  AMP.Multi_cld,
  by = c("Species")
)
summary_AMP.Multi$Significance = gsub(" ","",summary_AMP.Multi$Significance)
summary_AMP.Multi = merge(summary_AMP.Multi,AMP.Multi[,c("Species","fill")],by='Species')


F5.18.2 = ggplot(summary_AMP.Multi)+
  geom_rect(aes(xmin=as.numeric(factor(Species)) - 0.3,
                xmax = as.numeric(factor(Species)) + 0.3,
                ymax=Mean,ymin=10^-6,color=fill,fill=fill),
           position = position_dodge(0.8),stat = "identity",width=0.6,
           linewidth=1)+
  geom_errorbar(aes(x=Species,ymin=Mean-SEM,ymax=Mean+SEM,color=fill),
                position = position_dodge(0.8),stat = "identity",width=0.4,linewidth=1)+
    geom_jitter(data = AMP.Multi,
              aes(x=Species,y=Normalized_Conc,fill=fill,color=fill),
              position=position_jitterdodge(jitter.width = 0,jitter.height = 0,dodge.width = 0.8),
              pch = 21,stroke=0.1,size=3) +
  geom_text(
    aes(x=Species,y = (Mean + SEM) * 1.1, label = Significance),
    position = position_dodge(0.9),
    size = 3,
  )
