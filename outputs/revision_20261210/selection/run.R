# Run from project root. Definitions from the committed MetS analysis.
dest <- "outputs/revision_20261210/selection"
out <- tempfile(); dir.create(out)
d <- readRDS("01_data/processed/publication_ready_hidden_risk_data.rds")
g <- factor(ifelse(d$bmi<25,ifelse(d$whtr<0.5,"NC","CA"),ifelse(d$whtr<0.5,"BA","CO")),levels=c("NC","CA","BA","CO"))
source("outputs/revision_20261210/mets_checked/prepare.R")
r <- readRDS("01_data/processed/data_raw.rds")[j,]
stopifnot(all(r$id==d$id))
groups <- list(MRI=is.finite(d$mri_vat)&d$mri_vat>0&is.finite(d$mri_asat)&d$mri_asat>0,MetS=!is.na(new))
stopifnot(sum(groups$MRI)==24190,sum(groups$MetS)==5691,nrow(d)==47071)
# Source observations rather than imputed category codes. Education uses the recorded first response.
vars <- list(age=d$age,bmi=d$bmi,whtr=d$whtr,sleep=ifelse(r$x1160shui_mian>0,r$x1160shui_mian,NA),
 sex=d$sex,phenotype=g,smoking=factor(r$x20116chou_yan,0:2,c("Never","Previous","Current")),
 income=factor(r$x738shou_ru,1:5,c("<18k","18-31k","31-52k","52-100k",">100k")),
 education=factor(r$x6138jiao_yu,c(1:6,-7),c("Degree","A levels","O levels","CSE","NVQ","Other professional","None")),
 baseline_IPAQ=d$pa)
rows <- list()
for (ep in names(groups)) for(nm in names(vars)){
 mask <- groups[[ep]]; x <- vars[[nm]]
 for (level in if(is.factor(x)) levels(x) else "mean"){
 v <- if(is.factor(x)) as.numeric(x==level) else x
 a <- na.omit(v[mask]); b <- na.omit(v[!mask])
 pa <- mean(a); pb <- mean(b)
 sdpool <- if(is.factor(x)) sqrt((pa*(1-pa)+pb*(1-pb))/2) else sqrt((var(a)+var(b))/2)
 rows[[length(rows)+1L]] <- data.frame(endpoint=ep,variable=nm,level,available_n=sum(mask),unavailable_n=sum(!mask),missing_A=sum(mask)-length(a),missing_B=sum(!mask)-length(b),
 count_A=if(is.factor(x))sum(a) else NA,count_B=if(is.factor(x))sum(b) else NA,
 value_A=if(is.factor(x))100*pa else pa,value_B=if(is.factor(x))100*pb else pb,
 sd_A=if(is.factor(x))NA else sd(a),sd_B=if(is.factor(x))NA else sd(b),SMD=(pa-pb)/sdpool)
 }}
z <- do.call(rbind,rows)
write.csv(z,file.path(dest,"selection_table.csv"),row.names=FALSE)
for(ep in names(groups)){
 a<-subset(z,endpoint==ep);print(head(a[order(-abs(a$SMD)),c("variable","level","value_A","value_B","SMD")],8),row.names=FALSE)
}
