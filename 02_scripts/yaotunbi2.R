# =========================================================
# 完整中介分析脚本 - 腰臀比 yao_tun_bi
# =========================================================
rm(list=ls())
gc()
library(tidyverse)
library(here)
library(mediation)
library(broom)
library(ggplot2)
set.seed(123)

# -----------------------------
# 1. 数据加载
# -----------------------------
data_clean <- read.csv(here("01_data/processed/data_clean.csv"),
                       na.strings=c("", "NA", "NaN", "Inf", "-Inf"),
                       stringsAsFactors=FALSE)

# -----------------------------
# 2. 协变量
# -----------------------------
covariates <- c("nian_ling","xing_bie","x20116chou_yan",
                "x738shou_ru","x6138jiao_yu","x1160shui_mian","f.54.0.0")

# -----------------------------
# 3. 脑 IDP 变量
# -----------------------------
brain_idp_vars <- colnames(data_clean)[grep("^f_25", colnames(data_clean))]

# -----------------------------
# 4. 路径a + 路径b筛选
# -----------------------------
potential <- data.frame()
for(idp in brain_idp_vars){
  for(exp in c("healthy_diet_score","unhealthy_diet_score")){
    df <- data_clean[, c(idp, exp, covariates, "yao_tun_bi")]
    df <- df[complete.cases(df), ]
    if(nrow(df)<30) next
    
    # 路径a
    f_a <- as.formula(paste0(idp," ~ ",exp," + ", paste(covariates, collapse=" + ")))
    m_a <- lm(f_a, data=df)
    a_est <- tidy(m_a) %>% filter(term==exp) %>% pull(estimate)
    a_p   <- tidy(m_a) %>% filter(term==exp) %>% pull(p.value)
    
    # 路径b
    f_b <- as.formula(paste0("yao_tun_bi ~ ", idp," + ", paste(covariates, collapse=" + ")))
    m_b <- lm(f_b, data=df)
    b_est <- tidy(m_b) %>% filter(term==idp) %>% pull(estimate)
    b_p   <- tidy(m_b) %>% filter(term==idp) %>% pull(p.value)
    
    potential <- rbind(potential,
                       data.frame(idp=idp, exposure=exp,
                                  a_est=a_est, a_p=a_p,
                                  b_est=b_est, b_p=b_p))
  }
}

potential <- potential %>% arrange(desc(abs(a_est))) %>% slice(1:50)

# -----------------------------
# 5. 中介分析（正式）
# -----------------------------
med_results <- data.frame()
for(i in 1:nrow(potential)){
  idp <- potential$idp[i]
  exp <- potential$exposure[i]
  
  tryCatch({
    df <- data_clean[, c("yao_tun_bi", exp, idp, covariates,
                         if(exp=="healthy_diet_score") "unhealthy_diet_score" else "healthy_diet_score")]
    df <- df[complete.cases(df), ]
    if(nrow(df)<30) next
    
    df$mediator_var <- df[[idp]]
    
    f_m <- as.formula(paste0("mediator_var ~ ", exp," + ", paste(covariates, collapse=" + ")))
    f_y <- as.formula(paste0("yao_tun_bi ~ mediator_var + ", exp,
                             " + ", paste(covariates, collapse=" + "),
                             " + ", if(exp=="healthy_diet_score") "unhealthy_diet_score" else "healthy_diet_score"))
    
    m_m <- lm(f_m, data=df)
    m_y <- lm(f_y, data=df)
    
    med <- mediate(m_m, m_y, treat=exp, mediator="mediator_var",
                   boot=TRUE, sims=300, boot.ci.type="perc")
    
    res <- data.frame(idp=idp, exposure=exp,
                      acme=med$d1, acme_p=med$d1.p,
                      ci_l=med$d1.ci[1], ci_u=med$d1.ci[2],
                      total_effect=med$tau.coef,
                      prop_mediated=tryCatch(med$n1,error=function(e) NA_real_))
    med_results <- rbind(med_results,res)
    
  }, error=function(e){})
}

# FDR 校正
if(nrow(med_results)>0){
  med_results$acme_fdr <- p.adjust(med_results$acme_p,"fdr")
  sig_med <- med_results %>% filter(!is.na(acme_fdr) & acme_fdr<0.05)
}else{
  sig_med <- data.frame()
}

# -----------------------------
# 6. 保存结果
# -----------------------------
write.csv(med_results, here("03_results/tables/mediation_results_yao_tun_bi.csv"), row.names=F)
write.csv(sig_med, here("03_results/tables/significant_mediators_yao_tun_bi.csv"), row.names=F)

# -----------------------------
# 7. 绘制森林图
# -----------------------------
if(nrow(sig_med)>0){
  sig_med$label <- substr(sig_med$idp,1,10)
  p <- ggplot(sig_med, aes(x=acme, y=reorder(label, acme))) +
    geom_vline(xintercept=0, linetype="dashed", color="gray50") +
    geom_point(color="steelblue", size=2) +
    geom_errorbarh(aes(xmin=ci_l,xmax=ci_u), color="steelblue", height=0.2) +
    facet_wrap(~exposure, scales="free_y") +
    labs(title="Mediation Effects (Yao Tun Bi)", x="ACME", y="Brain IDP") +
    theme_classic()
  ggsave(here("03_results/figures/mediation_forest_yao_tun_bi.png"), p, width=10,height=10,dpi=300)
}

cat("\n=== 腰臀比中介分析完成 ===\n")
cat("潜在中介数量:", nrow(potential), "\n")
cat("显著中介数量:", nrow(sig_med), "\n")