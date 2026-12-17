# Run from project root. Reporting only: no PCA or clustering rerun.
required <- c('officer','flextable','readr','png')
missing <- required[!vapply(required, requireNamespace, logical(1), quietly=TRUE)]
if(length(missing)) stop('Install packages: ', paste(missing, collapse=', '))
root <- 'outputs/manuscript'
td <- file.path(root,'tables')
# Explicit paths only. No fallback to legacy figures.
# Figure 2 is the direct 600-dpi PNG output of the final R/12_mapping.R.
# Run the final mapping script first if the existing map is outdated.
paths <- c(table1=file.path(td,'Table_1_PCA_summary_dictionary_v3.csv'),
 table2=file.path(td,'Table_2_cluster_characteristics_dictionary_v3.csv'),
 figure1='outputs/figures/pca_cluster_map_pc1_pc3.png',
 figure2='outputs/maps/india_health_transition_clusters.png',
 dictionary='data/reference/indicator_dictionary_v2.csv')
if(any(!file.exists(paths))) stop('Missing inputs:\n',paste(paths[!file.exists(paths)],collapse='\n'))
map_dims <- dim(png::readPNG(paths[['figure2']],native=TRUE))
if (!identical(as.integer(map_dims), c(5100L,4800L))) {
 stop('Map dimensions differ from final Script 12 (4800 x 5100 pixels). Rerun R/12_mapping.R and inspect the map.',call.=FALSE)
}
message('Figure 2: ', normalizePath(paths[['figure2']]), ' (4800 x 5100 pixels)')
read_table <- function(p) readr::read_csv(p,show_col_types=FALSE,col_types=readr::cols(.default=readr::col_character()))
t1 <- read_table(paths[['table1']]); t2 <- read_table(paths[['table2']]); dict <- read_table(paths[['dictionary']])
stopifnot(nrow(t1)==3L,nrow(t2)==3L,ncol(t1)==6L,ncol(t2)==6L,
 identical(t1[['Principal component']],paste0('PC',1:3)),
 identical(as.integer(t2[['Number of States/UTs']]),c(5L,12L,18L)),
 abs(as.numeric(t1[['Cumulative variance (%)']][3])-61.2)<0.11,
 nrow(dict)==30L)
# Display-only terminology updates for legacy v3 CSVs.
fix_labels <- function(x) {
 x <- gsub('Women who ever attended school',dict$publication_label[dict$factsheet_number=='9'],x,fixed=TRUE)
 x <- gsub('Women who ever used the internet',dict$publication_label[dict$factsheet_number=='14'],x,fixed=TRUE)
 x <- gsub('utilization','utilisation',x,fixed=TRUE)
 x
}
t1[] <- lapply(t1,fix_labels); t2[] <- lapply(t2,fix_labels)
# Display-only typography; use Unicode escape for the minus sign.
t2[] <- lapply(t2, function(x) {
 x <- gsub("z\\s*=\\s*", "z = ", x, perl=TRUE)
 gsub("z = -", "z = \u2212", x, fixed=TRUE)
})
names(t2) <- sub('national mean','unweighted State/UT mean',names(t2),fixed=TRUE)
# Landscape A4, editable tables and one figure per page.
doc <- officer::read_docx()
doc <- officer::body_set_default_section(doc,officer::prop_section(page_size=officer::page_size(orient='landscape',width=8.27,height=11.69),page_margins=officer::page_mar(top=.65,bottom=.65,left=.65,right=.65)))
add_text <- function(doc,txt,size=10,bold=FALSE) officer::body_add_fpar(doc,officer::fpar(officer::ftext(txt,officer::fp_text(font.family='Arial',font.size=size,bold=bold))))
add_table <- function(doc,data,widths,title,note) {
 doc <- add_text(doc,title,12,TRUE)
 ft <- flextable::flextable(data)
 ft <- flextable::theme_booktabs(ft)
 ft <- flextable::font(ft,fontname='Arial',part='all')
 ft <- flextable::fontsize(ft,size=9,part='all')
 ft <- flextable::padding(ft,padding=4,part='all')
 ft <- flextable::width(ft,j=seq_along(widths),width=widths)
 ft <- flextable::align(ft,j=1:3,align='center',part='all')
 ft <- flextable::valign(ft,valign='top',part='all')
 ft <- flextable::set_table_properties(ft,layout='fixed',align='left',opts_word=list(split=FALSE,repeat_headers=TRUE))
 ft <- flextable::paginate(ft,init=FALSE,hdr_ftr=TRUE)
 doc <- flextable::body_add_flextable(doc,ft)
 add_text(doc,note,9)
}
add_figure <- function(doc,path,title,note) {
 doc <- add_text(doc,title,12,TRUE)
 dims <- dim(png::readPNG(path,native=TRUE)); ratio <- dims[2]/dims[1]
 w <- min(10,5.25*ratio); h <- w/ratio
 doc <- officer::body_add_fpar(doc,officer::fpar(officer::external_img(path,width=w,height=h),fp_p=officer::fp_par(text.align='center')))
 add_text(doc,note,9)
}
doc <- add_table(doc,t1,c(.85,1.0,1.0,2.65,2.65,1.85),'Table 1. Principal component analysis summary','Note: Dominant loadings are selected eigenvector coefficients. The first three principal components explained 61.2% of total variance. See Supplementary Table S2 for all retained-component loadings. PCA, principal component analysis; BMI, body mass index.')
doc <- officer::body_add_break(doc)
doc <- add_table(doc,t2,c(.55,1.3,.8,2.85,2.85,1.65),'Table 2. Characteristics of identified health-transition clusters','Note: z denotes the cluster mean of standardised indicator values relative to the unweighted mean across 35 States/UTs. Representative States/UTs are illustrative; complete membership is in Supplementary Table S1. BMI, body mass index; UT, Union Territory.')
doc <- officer::body_add_break(doc)
doc <- add_figure(doc,paths[['figure1']],'Figure 1. Health-transition clusters in principal-component space','PC1 and PC3 explain 32.8% and 9.3% of total variance, respectively. Clustering used three principal components. Crosses indicate centroids; dashed ellipses are descriptive. Arrows indicate the ten indicators with the strongest combined loadings on the displayed components. Circles, triangles and squares identify clusters 1, 2 and 3, respectively. Clusters 1, 2 and 3 denote Behavioural Risk, Undernutrition and Advanced Health Transition, respectively.')
doc <- officer::body_add_break(doc)
doc <- add_figure(doc,paths[['figure2']],'Figure 2. Geographical distribution of health-transition clusters in India','Manipur was not covered by NFHS-6. The map describes cluster membership; it does not represent a spatial statistical analysis.')
out <- file.path(root,'NFHS6_Main_Tables_and_Figures.docx')
if(file.exists(out)) stopifnot(file.copy(out,sub('\\.docx$',paste0('_backup_',format(Sys.time(),'%Y%m%d_%H%M%S'),'.docx'),out)))
print(doc,target=out)
message('Saved: ',normalizePath(out))
message('Verify final figure versions, embedded labels and pagination visually.')
