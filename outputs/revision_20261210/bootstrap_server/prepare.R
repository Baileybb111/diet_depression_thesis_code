# Run from project root, passing a private transfer directory.
dst <- commandArgs(TRUE)[1]
imp <- readRDS("04_outputs/todo_20260726_locked/covariate_imputation_MICE_m20_with_labour.rds")
for(i in 1:20){
 x <- mice::complete(imp,i)
 x$pa_factor <- factor(round(x$pa_num),levels=0:2)
 X <- model.matrix(~hds_z+uds_z+age+sex+smoking+income+education+sleep+pa_factor,x)
 Y <- as.matrix(x[c("bmi_z","wc_z","whtr_z","whr_z")])
 stopifnot(nrow(X)==47071, nrow(Y)==47071,!anyNA(X),!anyNA(Y))
 rownames(X)<-NULL;rownames(Y)<-NULL
 if(i==1)saveRDS(Y,file.path(dst,"Y.rds")) else stopifnot(identical(Y,readRDS(file.path(dst,"Y.rds"))))
 saveRDS(X,file.path(dst,sprintf("X%02d.rds",i)))
}
