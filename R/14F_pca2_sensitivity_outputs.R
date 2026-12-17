# 14F_pca2_sensitivity_outputs.R
# Publication outputs only: no model fitting or changes to saved objects.
if (!requireNamespace('ggplot2', quietly = TRUE)) stop('Install ggplot2 first.')
if (!requireNamespace('ggalluvial', quietly = TRUE)) stop('Install ggalluvial first.')
input_dir <- 'outputs/pca2_sensitivity'
output_dir <- 'outputs/pca2_publication'
read_input <- function(name) read.csv(file.path(input_dir, name), check.names = FALSE, stringsAsFactors = FALSE)
s <- read_input('pca2_sensitivity_summary.csv')
m <- read_input('pca2_membership_comparison.csv')
stopifnot(nrow(s)==2L, setequal(s$Representation,c('PCA3','PCA2')), nrow(m)==35L, !anyDuplicated(m$State), !anyNA(m))
a <- s[s$Representation=='PCA3',]; b <- s[s$Representation=='PCA2',]
changed <- m$PCA3_cluster != m$PCA2_cluster_aligned
stopifnot(all(changed == m$Membership_changed), sum(changed)==b$States_changed, isTRUE(all.equal(100*mean(!changed),b$Exact_agreement_pct)))
profiles <- c('Behavioural Risk Transition','Undernutrition Transition','Advanced Health Transition')
stopifnot(all(m$PCA3_profile == profiles[m$PCA3_cluster]), all(m$PCA2_matched_profile == profiles[m$PCA2_cluster_aligned]))
ct <- table(factor(m$PCA3_cluster,levels=1:3),factor(m$PCA2_cluster_aligned,levels=1:3))
stopifnot(all(rowSums(ct)==c(5,12,18)), all(colSums(ct)==c(4,14,17)))
# Independently check ARI from contingency counts.
c2 <- function(x) x*(x-1)/2
expected <- sum(c2(rowSums(ct)))*sum(c2(colSums(ct)))/c2(sum(ct))
ari <- (sum(c2(ct))-expected)/((sum(c2(rowSums(ct)))+sum(c2(colSums(ct))))/2-expected)
stopifnot(isTRUE(all.equal(ari,b$ARI_vs_primary)))
dir.create(output_dir,recursive=TRUE,showWarnings=FALSE)
fields <- c('Components','Variance_explained_pct','ARI_vs_primary','Exact_agreement_pct','States_changed','Average_silhouette','Calinski_Harabasz','Dunn_index','Negative_silhouette_pct','Minimum_cluster_size','Maximum_cluster_size','Cluster_size_ratio')
labels <- c('Principal components','Variance explained (%)','Adjusted Rand index vs primary','Exact membership agreement (%)','Geographical units changing membership','Average silhouette width','Calinski-Harabasz index','Dunn index','Negative silhouette observations (%)','Minimum cluster size','Maximum cluster size','Cluster size ratio')
digits <- c(0,2,3,1,0,3,3,3,1,0,0,2)
fmt <- function(x) vapply(seq_along(fields),function(i) formatC(x[[fields[i]]],digits=digits[i],format='f'),character(1))
tab <- data.frame(Metric=labels,PCA3=fmt(a),PCA2=fmt(b),check.names=FALSE)
for(i in 1:3) tab <- rbind(tab,data.frame(Metric=paste0(profiles[i],' (n)'),PCA3=as.character(rowSums(ct)[i]),PCA2=as.character(colSums(ct)[i])))
changes <- m[changed,c('State','PCA3_profile','PCA2_matched_profile')]
changes <- changes[order(changes$State),]
write.csv(tab,file.path(output_dir,'Table_S7A_pca2_comparison.csv'),row.names=FALSE)
write.csv(changes,file.path(output_dir,'Table_S7B_membership_changes.csv'),row.names=FALSE)
write.csv(data.frame(PCA3=profiles,setNames(as.data.frame.matrix(ct),profiles),check.names=FALSE),file.path(output_dir,'Table_S7_crosstab.csv'),row.names=FALSE)
short <- c('Behavioural risk','Undernutrition','Advanced health')
flows <- as.data.frame(ct,stringsAsFactors=FALSE)
names(flows) <- c('from','to','n')
flows <- flows[flows$n>0,]
flows$from <- factor(short[as.integer(as.character(flows$from))],levels=short)
flows$to <- factor(short[as.integer(as.character(flows$to))],levels=short)
cols <- setNames(c('#D55E00','#0072B2','#009E73'),short)
p <- ggplot2::ggplot(flows,ggplot2::aes(axis1=from,axis2=to,y=n)) +
 ggalluvial::geom_alluvium(ggplot2::aes(fill=from),width=.13,alpha=.55,reverse=FALSE) +
 ggalluvial::geom_stratum(ggplot2::aes(fill=ggplot2::after_stat(stratum)),width=.13,colour='white',reverse=FALSE) +
 ggplot2::scale_fill_manual(values=cols,guide='none') +
 ggplot2::scale_x_discrete(limits=c('PCA3 (primary)','PCA2 (sensitivity)'),expand=c(.48,.48)) +
 ggplot2::scale_y_continuous(breaks=seq(0,35,5),expand=c(0,.02)) +
 ggplot2::labs(x=NULL,y='Number of states and UTs') +
 ggplot2::theme_classic(base_size=12) + ggplot2::theme(axis.ticks.x=ggplot2::element_blank(),axis.text.x=ggplot2::element_text(face='bold',colour='black'),plot.margin=ggplot2::margin(12,18,12,18))
# With reverse=FALSE, factor levels are stacked from bottom to top.
left_y <- cumsum(rowSums(ct))-rowSums(ct)/2
right_y <- cumsum(colSums(ct))-colSums(ct)/2
p <- p + ggplot2::annotate('text',x=0.91,y=left_y,label=paste0(short,'\n(n = ',rowSums(ct),')'),hjust=1,size=3.2) + ggplot2::annotate('text',x=2.09,y=right_y,label=paste0(short,'\n(n = ',colSums(ct),')'),hjust=0,size=3.2)
ggplot2::ggsave(file.path(output_dir,'Figure_S5_pca2_alluvial.png'),p,width=10,height=5.5,dpi=600,bg='white')
ggplot2::ggsave(file.path(output_dir,'Figure_S5_pca2_alluvial.pdf'),p,width=10,height=5.5,bg='white')
writeLines(c('Additional retrospective sensitivity analysis; original validation framework unchanged.',sprintf('ARI = %.3f; %d of %d units retained membership after label alignment.',ari,sum(!changed),nrow(m)),'PCA2 profile labels are matched to primary labels, not independently characterised profiles. Internal metrics are calculated in different PCA spaces. Flows count geographical units, not people or temporal transitions.'),file.path(output_dir,'Table_S7_Figure_S5_notes.txt'))
print(tab,row.names=FALSE); print(changes,row.names=FALSE); print(ct)
cat('\nOutputs:',output_dir,'\n')
