# Source before fitting models. Keep participant-level records in memory.
library(data.table)
raw_ids <- readRDS("01_data/processed/data_raw.rds")$id
stopifnot(!anyDuplicated(raw_ids), !anyDuplicated(d$id))
j <- match(d$id,raw_ids)
stopifnot(!anyNA(j))
extra <- "/Users/apple/Desktop/返修补充数据"
source_dir <- "/Users/apple/Desktop/ukbb数据"
read_keyed <- function(field) {
 x <- fread(file.path(source_dir,field))
 stopifnot(identical(names(x),c("f.eid",field)), !anyDuplicated(x[[1]]))
 k <- match(d$id,x[[1]])
 stopifnot(!anyNA(k))
 x[[2]][k]
}
female <- sapply(0:3,function(a) {
 f <- paste0("f.6153.2.",a)
 x <- fread(file.path(extra,paste0(f,".csv")))
 stopifnot(identical(names(x),f), nrow(x)==length(raw_ids))
 x[[1]][j]
})
male <- sapply(0:2,function(a) read_keyed(paste0("f.6177.2.",a)))
stopifnot(!any(!is.na(female[d$sex=="Male",])),!any(!is.na(male[d$sex=="Female",])))
q <- cbind(female,male)
has <- function(m,code) rowSums(m==code,na.rm=TRUE)>0
dict <- fread(file.path("outputs/revision_20261210","ukb_coding4.tsv"))
# Listed drug products; exclude equipment and use the class questionnaire for BP.
patterns <- c(glucose="metformin|glucophage|glucovance|glibenclamide|gliclazide|glipizide|glimepiride|glurenorm|gliquidone|tolbutamide|tolazamide|glibenese|minodiab|daonil|diamicron|amaryl|repaglinide|nateglinide|acarbose|glucobay|pioglitazone|rosiglitazone|sitagliptin|vildagliptin|linagliptin|saxagliptin|alogliptin|gliflozin|liraglutide|exenatide|dulaglutide|semaglutide|insulin|humulin|novorapid|novomix|lantus|levemir|insulatard|humalog|actrapid|mixtard|byetta|victoza|januvia|janumet|avandia|avandamet|actos",
lipid="atorvastatin|rosuvastatin|simvastatin|pravastatin|fluvastatin|lovastatin|pitavastatin|ezetimibe|fenofibrate|bezafibrate|ciprofibrate|gemfibrozil|lipitor|crestor|zocor|lipostat|lescol|ezetrol|inegy|bezahlip|lipantil")
drug <- sapply(0:47,function(a) read_keyed(paste0("f.20003.2.",a)))
flags <- list()
for (nm in names(patterns)) {
 use <- grepl(patterns[nm],dict$meaning,ignore.case=TRUE) & !grepl("needle|syringe|test strip|pump|lancet|device",dict$meaning,ignore.case=TRUE)
 codes <- dict$coding[use]
 flags[[nm]] <- Reduce("|",lapply(seq_len(ncol(drug)),function(k) drug[,k] %in% codes))
 write.csv(dict[use & coding %in% unique(as.vector(drug))],file.path(out,paste0(nm,"_codes_observed.csv")),row.names=FALSE)
}
lipid <- has(q,1) | flags$lipid
anti <- has(q,3) | flags$glucose
bp <- has(q,2) | d$f.4080.2.0>=130 | d$f.4079.2.0>=85
glucose <- anti | d$hba1c>=48 | d$f.2443.2.0==1
# Reproduce original "any available evidence" glucose rule for negative findings.
glucose[is.na(glucose) & (!is.na(d$hba1c) | d$f.2443.2.0 %in% c(0,1))] <- FALSE
tg <- lipid | d$triglycerides>=1.7
hdl <- d$hdl < ifelse(d$sex=="Male",1,1.3)
double <- as.integer((bp+glucose+tg+(lipid|hdl))>=2)
new <- as.integer((bp+glucose+tg+hdl)>=2)
stopifnot(all(is.na(new) | (!is.na(double) & new<=double)))
sets <- list(double_all=double,double_matched=ifelse(is.na(new),NA,double),revised=new,
             exclude_lipid=ifelse(lipid,NA,new),exclude_glucose=ifelse(anti,NA,new))
prev <- do.call(rbind,lapply(names(sets),function(s) do.call(rbind,lapply(levels(g),function(k){
 y<-sets[[s]][g==k]; data.frame(model=s,group=k,n=sum(!is.na(y)),cases=sum(y,na.rm=TRUE),percent=100*mean(y,na.rm=TRUE))
}))))
write.csv(prev,file.path(out,"prevalence.csv"),row.names=FALSE)
write.csv(data.frame(n=nrow(d),female_respondents=sum(rowSums(!is.na(female))>0),male_respondents=sum(rowSums(!is.na(male))>0),diabetes_medication=sum(anti),metformin=sum(has(drug,1140884600)),missed_metformin=sum(has(drug,1140884600)&!anti)),file.path(out,"audit.csv"),row.names=FALSE)
