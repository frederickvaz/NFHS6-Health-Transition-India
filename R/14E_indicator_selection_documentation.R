# Reporting only: retrospective documentation of indicator selection
# Run from project root. Does not modify existing analytical objects.
d <- read.csv('data/reference/indicator_dictionary_v2.csv', stringsAsFactors=FALSE, fileEncoding='UTF-8')
a <- read.csv('outputs/tables/variable_retention_decisions.csv', stringsAsFactors=FALSE)
p <- readRDS('data/processed/dimension_reduction.rds')
h <- read.csv('outputs/tables/high_correlation_pairs.csv', stringsAsFactors=FALSE)
ids <- c(7,9,14,18,21,25,30,35,38,44,62,69,70,72,73,74,75,76,77,80,83,86,89,90,92,93,98,99,100,101)
domains <- c(7,6,6,1,1,1,2,2,2,2,2,rep(3,8),rep(4,4),6,6,6,rep(5,4))
domain_names <- c('Demographic and reproductive transition','Maternal and child healthcare','Nutritional transition','Metabolic risk','Behavioural risk',"Social development and women's empowerment",'Health system coverage')
rationale <- c('Financial protection and access to healthcare','Educational exposure among females','Digital information access among women','Population fertility patterns','Use of modern fertility regulation methods','Unmet demand for family planning','Coverage of antenatal care contacts','Use of institutional childbirth services','Obstetric intervention and service utilisation; higher rates are not necessarily favourable','Childhood preventive service coverage','Early infant feeding practices','Chronic childhood nutritional deficits','Acute childhood nutritional deficits','Composite childhood nutritional deficits','Emerging childhood excess weight','Adult thinness among women','Adult thinness among men','Excess body weight among women','Excess body weight among men','Elevated glucose or treatment among women','Elevated glucose or treatment among men','Elevated blood pressure or treatment among women','Elevated blood pressure or treatment among men','Participation in household decisions','Financial inclusion among women','Personal mobile phone access among women','Tobacco exposure among women','Tobacco exposure among men','Alcohol consumption among women','Alcohol consumption among men')
stopifnot(length(ids)==30, length(domains)==30, length(rationale)==30, !anyDuplicated(d$variable_name), !anyDuplicated(a$variable), setequal(p$retained_variables,d$variable_name), setequal(p$retained_variables,a$variable), setequal(ids,d$factsheet_number))
d <- d[match(ids,d$factsheet_number),]; a <- a[match(d$variable_name,a$variable),]
h <- h[abs(h$correlation)>=0.85,]
partners <- vapply(d$variable_name,function(v){ rows <- h[h$variable_1==v | h$variable_2==v,]; other <- ifelse(rows$variable_1==v,rows$variable_2,rows$variable_1); paste(sprintf('%s (r=%.3f)',d$publication_label[match(other,d$variable_name)],rows$correlation),collapse='; ')},character(1))
stopifnot(sum(a$missing_n)==2, all(a$high_correlation_count==vapply(d$variable_name,function(v)sum(h$variable_1==v | h$variable_2==v),integer(1))))
reason <- rep('Distinct substantive contribution; no high-correlation flag.',30)
reason[ids %in% c(74,75)] <- 'Retains sex-specific nutritional information distinct from digital access, despite correlation.'
reason[ids %in% c(80,83,86,89)] <- 'Retains sex-specific metabolic risk information despite correlation.'
reason[ids==93] <- 'Captures digital inclusion rather than nutritional status, despite correlation.'
reason[ids==62] <- 'Captures infant feeding; two missing values addressed by median imputation.'
out <- data.frame(Domain=domain_names[domains], `NFHS-6 indicator number`=ids, Indicator=d$official_nfhs6_indicator, Unit=d$unit, `Epidemiological rationale`=rationale, `Missing observations (n)`=a$missing_n, `Variability assessment`=a$variability_status, `High correlation flag`=ifelse(a$high_correlation_count>0,'Yes','No'), `Correlated indicators`=partners, Decision='Retained', `Retrospective retention rationale`=reason, check.names=FALSE)
out <- out[order(domains,ids),]
dir.create('outputs/indicator_documentation',recursive=TRUE,showWarnings=FALSE)
write.csv(out,'outputs/indicator_documentation/Table_S6_indicator_selection.csv',row.names=FALSE,fileEncoding='UTF-8')
writeLines(c('Domain assignments and rationales are retrospective proposals for author verification, not contemporaneous selection records.','Definitions reproduced from project indicator dictionary; verify against original fact sheets.','Missingness and correlation flags refer to pre-imputation assessment.','Retention verified against saved PCA object. No analytical objects changed.'),'outputs/indicator_documentation/Table_S6_notes.txt')
print(table(out$Domain)); cat('Indicators:',nrow(out),'\nMissing cells:',sum(a$missing_n),'\nFlagged indicators:',sum(a$high_correlation_count>0),'\nHigh correlation pairs:',nrow(h),'\n')
