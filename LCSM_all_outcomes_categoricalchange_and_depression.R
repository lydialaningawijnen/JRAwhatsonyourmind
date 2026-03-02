#-------------------------------
# LCSM, reported in Table 3
#-------------------------------
library(misty)
library(dplyr)
library(lavaan)
setsource()
load("workspace_incl_interaction_catvicdif_11.5.2025.RData")

#first, calculate interactions
svdat$joinint <- svdat$JOINT * svdat$vicdif_binary
svdat$bdefint <- svdat$DEFT * svdat$vicdif_binary

summary(svdat$DEPT1)
summary(svdat$VICT1)
summary(svdat$age2_w1)

#center continuous variables - if not done yet
#svdat$DEPT1 <- center(svdat$DEPT1)
#svdat$VICT1 <- center(svdat$VICT1)
#svdat$age2_w1 <- center(svdat$age2_w1)

#unconditional change
modelSBunc <- '
 # measurement models
  M1 =~ m1*SBLAME
  M2 =~ m1*SBLAME2
  dSB =~ 1*M2
  
# regression models
  M2 ~ 1*M1 # Regression of M2 on M1
  dSB ~ bm*M1 
  
# intercepts
  M1 ~ im*1
  M2 ~ 0*1
  dSB ~ iml*1

# (co)variances latent variables
  M2 ~~ 0*M2   
 dSB ~~ dSB 
  M1 ~~ M1
  
# Defined parameters  
  mdl := iml + im*bm '

modelSBunc_fit <- sem(modelSBunc, data = svdat, effect.coding=T, estimator="MLR", cluster="classID", missing = "fiml", fixed.x = FALSE)
summary(modelSBunc_fit, standardized = T, fit.measures = T, rsquare = T)


#Model 2
modelSB <- '
 # measurement models
  M1 =~ m1*SBLAME
  M2 =~ m1*SBLAME2
  dSB =~ 1*M2
# regression models
  M2 ~ 1*M1 # Regression of M2 on M1
  dSB ~ bm*M1 + dm*gender + vdm*age2_w1 +gm*JOINT + am*DEFT + vm*VICT1 + qm*vicdif_binary
  + dpm*DEPT1
# intercepts
  M1 ~ im*1
  M2 ~ 0*1
  dSB ~ iml*1
  gender ~ id*1
  age2_w1 ~ ivd*1
  JOINT ~ ig*1
  DEFT ~ ia*1
  VICT1 ~ iv*1
  vicdif_binary ~ iq*1
  DEPT1 ~ idep*1
# (co)variances latent variables
  M2 ~~ 0*M2   
 dSB ~~ dSB 
  M1 ~~ M1
  
# between variables      
  M1 ~~ gender + age2_w1 + JOINT + DEFT + VICT1 + vicdif_binary + DEPT1
  gender ~~ gender + age2_w1 + JOINT + DEFT + VICT1 + vicdif_binary + DEPT1
  age2_w1 ~~ age2_w1 + JOINT + DEFT + VICT1 + vicdif_binary + DEPT1
  JOINT ~~ JOINT + DEFT + VICT1 + vicdif_binary + DEPT1
  DEFT ~~ DEFT + VICT1 + vicdif_binary + DEPT1
  VICT1 ~~ VICT1 + vicdif_binary + DEPT1
  vicdif_binary ~~ vicdif_binary + DEPT1
# Defined parameters  
  mdl := iml + im*bm + id*dm +ivd*vdm +ig*gm + ia*am  +iv*vm + iq*qm + idep*dpm'

modelSB_fit <- sem(modelSB, data = svdat, effect.coding=T, estimator="MLR", cluster="classID", missing = "fiml", fixed.x = FALSE)
summary(modelSB_fit, standardized = T, fit.measures = T, rsquare = T)

# Extract variance of latent variable dSB
dSB_var <- parameterEstimates(modelSB_fit) %>%
  filter(op == "~~", lhs == "dSB", rhs == "dSB") %>%
  pull(est)

# Then compute SD
dSB_sd <- sqrt(dSB_var)

# Grab unstandardized regression paths to dSB
unstd <- parameterEstimates(modelSB_fit) %>%
  filter(op == "~", lhs == "dSB", rhs %in% c("gender", "JOINT", "DEFT", "vicdif_binary"))

# Compute std.y
unstd$std.y <- unstd$est / dSB_sd

# View table
unstd %>% select(lhs, rhs, est, std.y, se, pvalue)


#with interactions
modelSBint <- '
 # measurement models
  M1 =~ m1*SBLAME
  M2 =~ m1*SBLAME2
  dSB =~ 1*M2
# regression models
  M2 ~ 1*M1 # Regression of M2 on M1
  dSB ~ bm*M1 + dm*gender + vdm*age2_w1 +gm*JOINT + am*DEFT + vim*  VICT1 +  qm*vicdif_binary + jm*joinint + bdm*bdefint + dpm*DEPT1
# intercepts
  M1 ~ im*1
  M2 ~ 0*1
  dSB ~ iml*1
  gender ~ id*1
  age2_w1 ~ ivd*1
  JOINT ~ ig*1
  DEFT ~ ia*1
  joinint ~ ij*1
  bdefint ~ ibd*1
  vicdif_binary ~ iq*1
  VICT1 ~ ivi*1
  DEPT1 ~ idep*1
# (co)variances latent variables
  M2 ~~ 0*M2   
 dSB ~~ dSB 
  M1 ~~ M1
  
# between variables      
  M1 ~~ gender + age2_w1 + JOINT + DEFT  + joinint + bdefint  +   VICT1 + vicdif_binary + DEPT1
  gender ~~ gender + age2_w1 + JOINT + DEFT + joinint + bdefint  +   VICT1 + vicdif_binary+ DEPT1
  age2_w1 ~~ age2_w1 + JOINT + DEFT  + joinint + bdefint +   VICT1 + vicdif_binary + DEPT1
  JOINT ~~ JOINT + DEFT  + joinint + bdefint +   VICT1 + vicdif_binary + DEPT1
  DEFT ~~ DEFT + joinint + bdefint+   VICT1  + vicdif_binary + DEPT1
  joinint ~~ joinint + bdefint +   VICT1 + vicdif_binary + DEPT1
   bdefint ~~ bdefint +   VICT1 + vicdif_binary + DEPT1
     VICT1 ~~   VICT1 + vicdif_binary + DEPT1
   vicdif_binary ~~ vicdif_binary + DEPT1
# Defined parameters  
  mdl := iml + im*bm + id*dm +ivd*vdm +ig*gm + ia*am  + jm*ij + bdm*ibd + ivi*vim + iq*qm +idep*dpm'

modelSBint_fit <- sem(modelSBint, data = svdat, effect.coding=T, estimator="MLR", cluster="classID", missing = "fiml", fixed.x = FALSE)
summary(modelSBint_fit, standardized = T, fit.measures = T, rsquare = T)


# 1. Extract variance of latent outcome dSB
dSB_var <- parameterEstimates(modelSBint_fit) %>%
  filter(op == "~~", lhs == "dSB", rhs == "dSB") %>%
  pull(est)

# 2. Compute SD of latent outcome
dSB_sd <- sqrt(dSB_var)

# 3. Get unstandardized regression coefficients (including interactions)
unstd_int <- parameterEstimates(modelSBint_fit) %>%
  filter(op == "~", lhs == "dSB", rhs %in% c(
    "gender", "JOINT", "DEFT", "vicdif_binary", "joinint", "bdefint", "VICT1", "DEPT1"
  ))

# 4. Compute std.y manually
unstd_int$std.y <- unstd_int$est / dSB_sd

# 5. View the results
unstd_int %>% select(lhs, rhs, est, std.y, se, pvalue)

#unconditional change
modelHLPLSunc <- '
 # measurement models
  M1 =~ m1*HLPLS
  M2 =~ m1*HLPLS2
  dSB =~ 1*M2
  
# regression models
  M2 ~  1*M1 # Regression of M2 on M1
  dSB ~~  bm*M1 
  
# intercepts
  M1 ~ im*1
  M2 ~ 0*1
  dSB ~ iml*1

# (co)variances latent variables
  M2 ~~ 0*M2   
 dSB ~~ dSB 
  M1 ~~ M1
  
# Defined parameters  
  mdl := iml + im*bm '

modelHLPLSunc_fit <- sem(modelHLPLSunc, data = svdat, effect.coding=T, estimator="MLR", cluster="classID", missing = "fiml", fixed.x = FALSE)
summary(modelHLPLSunc_fit, standardized = T, fit.measures = T, rsquare = T)


#Model 2
modelHLPLS <- '
 # measurement models
  M1 =~ m1*HLPLS
  M2 =~ m1*HLPLS2
  dSB =~ 1*M2
# regression models
  M2 ~ 1*M1 # Regression of M2 on M1
  dSB ~ bm*M1 + dm*gender + vdm*age2_w1 +gm*JOINT + am*DEFT + vm*VICT1 + qm*vicdif_binary
  + dpm*DEPT1
# intercepts
  M1 ~ im*1
  M2 ~ 0*1
  dSB ~ iml*1
  gender ~ id*1
  age2_w1 ~ ivd*1
  JOINT ~ ig*1
  DEFT ~ ia*1
  VICT1 ~ iv*1
  vicdif_binary ~ iq*1
  DEPT1 ~ idep*1
# (co)variances latent variables
  M2 ~~ 0*M2   
 dSB ~~ dSB 
  M1 ~~ M1
  
# between variables      
  M1 ~~ gender + age2_w1 + JOINT + DEFT + VICT1 + vicdif_binary + DEPT1
  gender ~~ gender + age2_w1 + JOINT + DEFT + VICT1 + vicdif_binary + DEPT1
  age2_w1 ~~ age2_w1 + JOINT + DEFT + VICT1 + vicdif_binary + DEPT1
  JOINT ~~ JOINT + DEFT + VICT1 + vicdif_binary + DEPT1
  DEFT ~~ DEFT + VICT1 + vicdif_binary + DEPT1
  VICT1 ~~ VICT1 + vicdif_binary + DEPT1
  vicdif_binary ~~ vicdif_binary + DEPT1
# Defined parameters  
  mdl := iml + im*bm + id*dm +ivd*vdm +ig*gm + ia*am  +iv*vm + iq*qm + idep*dpm'

modelHLPLS_fit <- sem(modelHLPLS, data = svdat, effect.coding=T, estimator="MLR", cluster="classID", missing = "fiml", fixed.x = FALSE)
summary(modelHLPLS_fit, standardized = T, fit.measures = T, rsquare = T)

# Extract variance of latent variable dSB
dSB_var <- parameterEstimates(modelHLPLS_fit) %>%
  filter(op == "~~", lhs == "dSB", rhs == "dSB") %>%
  pull(est)

# Then compute SD
dSB_sd <- sqrt(dSB_var)

# Grab unstandardized regression paths to dSB
unstd <- parameterEstimates(modelHLPLS_fit) %>%
  filter(op == "~", lhs == "dSB", rhs %in% c("gender", "JOINT", "DEFT", "vicdif_binary"))

# Compute std.y
unstd$std.y <- unstd$est / dSB_sd

# View table
unstd %>% select(lhs, rhs, est, std.y, se, pvalue)

# Intearaction model, and estimated paramets to plot interaction:
# retrieve estimates for those who decrease vs. those who remain stable/increase
summary(svdat$HLPLS)
modelHLPLSint <- '
 # measurement models
  M1 =~ m1*HLPLS
  M2 =~ m1*HLPLS2
  dSB =~ 1*M2
# regression models
  M2 ~ 1*M1 # Regression of M2 on M1
  dSB ~ bm*M1 + dm*gender + vdm*age2_w1 +gm*JOINT + am*DEFT + vim*VICT1 + qm*vicdif_binary + jm*joinint + bdm*bdefint + dpm*DEPT1
# intercepts
  M1 ~ im*1
  M2 ~ 0*1
  dSB ~ iml*1
  gender ~ id*1
  age2_w1 ~ ivd*1
  JOINT ~ ig*1
  DEFT ~ ia*1
  joinint ~ ij*1
  bdefint ~ ibd*1
  vicdif_binary ~ iq*1
  VICT1 ~ ivi*1
  DEPT1 ~ idep*1
# (co)variances latent variables
  M2 ~~ 0*M2   
 dSB ~~ dSB 
  M1 ~~ M1
  
# between variables      
  M1 ~~ gender + age2_w1 + JOINT + DEFT  + joinint + bdefint  +   VICT1 + vicdif_binary + DEPT1
  gender ~~ gender + age2_w1 + JOINT + DEFT + joinint + bdefint  +   VICT1 + vicdif_binary+ DEPT1
  age2_w1 ~~ age2_w1 + JOINT + DEFT  + joinint + bdefint +   VICT1 + vicdif_binary + DEPT1
  JOINT ~~ JOINT + DEFT  + joinint + bdefint +   VICT1 + vicdif_binary + DEPT1
  DEFT ~~ DEFT + joinint + bdefint+   VICT1  + vicdif_binary + DEPT1
  joinint ~~ joinint + bdefint +   VICT1 + vicdif_binary + DEPT1
  bdefint ~~ bdefint +   VICT1 + vicdif_binary + DEPT1
  VICT1 ~~   VICT1 + vicdif_binary + DEPT1
  vicdif_binary ~~ vicdif_binary + DEPT1
  
# Defined parameters  
  mdl           := iml + im*bm + id*dm +ivd*vdm +ig*gm + iq*qm + ia*am  + jm*ij  + ivi*vim + idep*dpm 
  mdldefdecr    := iml + im*bm + id*dm +ivd*vdm +ig*gm                  + jm*ij + ivi*vim  + idep*dpm
  mdldefincr    := iml + im*bm + id*dm +ivd*vdm +ig*gm + iq*qm          + jm*ij + ivi*vim  + idep*dpm 
  mdlnondefdecr := iml + im*bm + id*dm +ivd*vdm +ig*gm +        + ia*am + jm*ij + ivi*vim  + idep*dpm 
  mdlnondefincr := iml + im*bm + id*dm +ivd*vdm +ig*gm + iq*qm  + ia*am + jm*ij + ivi*vim  + idep*dpm 
  mdl2           := iml + im*bm + id*dm +ivd*vdm +ig*gm                  + jm*ij  + ivi*vim + idep*dpm 
  
  defdecr := mdldefdecr +  am + qm + bdm #the effect while removing effect of non-significant covariates
  defincr := mdldefincr  + am 
  nondefdecr:= mdlnondefdecr  + qm 
  nondefincr := mdlnondefincr
 '

modelHLPLSint_fit <- sem(modelHLPLSint, data = svdat, effect.coding=T, estimator="MLR", cluster="classID", missing = "fiml", fixed.x = FALSE)
summary(modelHLPLSint_fit, standardized = T, fit.measures = T, rsquare = T)
parameterestimates(modelHLPLSint_fit)
standardizedsolution(modelHLPLSint_fit)

# 1. Extract variance of latent outcome dSB
dSB_var <- parameterEstimates(modelHLPLSint_fit) %>%
  filter(op == "~~", lhs == "dSB", rhs == "dSB") %>%
  pull(est)

# 2. Compute SD of latent outcome
dSB_sd <- sqrt(dSB_var)

# 3. Get unstandardized regression coefficients (including interactions)
unstd_int <- parameterEstimates(modelHLPLSint_fit) %>%
  filter(op == "~", lhs == "dSB", rhs %in% c(
    "gender", "JOINT", "DEFT", "vicdif_binary", "joinint", "bdefint", "VICT1", "DEPT1"
  ))

# 4. Compute std.y manually
unstd_int$std.y <- unstd_int$est / dSB_sd

# 5. View the results
unstd_int %>% select(lhs, rhs, est, std.y, se, pvalue)

# Load required libraries
library(ggplot2)
library(showtext)

# Load Times New Roman font
font_add(family = "Times New Roman", regular = "times.ttf")
showtext_auto()

# Data for Helplessness
plot_data <- data.frame(
  Defended = factor(c("Defended", "Defended", "Non-defended", "Non-defended"),
                    levels = c("Non-defended", "Defended")),
  Victimization = factor(c("Decreased", "Stable/Increased", "Decreased", "Stable/Increased"),
                         levels = c("Stable/Increased", "Decreased")),
  Estimate = c(-0.140, -0.029, 0.022, -0.013),
  CI_low = c(-0.268, -0.141, -0.091, -0.139),
  CI_high = c(-0.011, 0.083, 0.134, 0.114)
)

# Create the plot
ggplot(plot_data, aes(x = Defended, y = Estimate, shape = Victimization)) +
  geom_point(position = position_dodge(width = 0.5), size = 3, color = "black") +
  geom_errorbar(aes(ymin = CI_low, ymax = CI_high),
                width = 0.1,
                position = position_dodge(width = 0.5),
                color = "black") +
  scale_shape_manual(values = c(16, 1)) +  # Solid and open circles
  theme_classic(base_family = "Times New Roman", base_size = 12) +
  labs(
    x = "Defended Status",
    y = "Change in Helplessness",
    shape = "Victimization Change"
  ) +
  theme(
    legend.position = "top",
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 11),
    text = element_text(size = 12, family = "Times New Roman")
  )

#unconditional change
modelEXTSOLunc <- '
 # measurement models
  M1 =~ m1*EXTSOL
  M2 =~ m1*EXTSOL2
  dSB =~ 1*M2
  
# regression models
  M2 ~ 1*M1 # Regression of M2 on M1
  dSB ~ bm*M1 
  
# intercepts
  M1 ~ im*1
  M2 ~ 0*1
  dSB ~ iml*1

# (co)variances latent variables
  M2 ~~ 0*M2   
 dSB ~~ dSB 
  M1 ~~ M1
  
# Defined parameters  
  mdl := iml + im*bm '

modelEXTSOLunc_fit <- sem(modelEXTSOLunc, data = svdat, effect.coding=T, estimator="MLR", cluster="classID", missing = "fiml", fixed.x = FALSE)
summary(modelEXTSOLunc_fit, standardized = T, fit.measures = T, rsquare = T)

#Model 2
modelEXTSOL <- '
 # measurement models
  M1 =~ m1*EXTSOL
  M2 =~ m1*EXTSOL2
  dSB =~ 1*M2
# regression models
  M2 ~ 1*M1 # Regression of M2 on M1
  dSB ~ bm*M1 + dm*gender + vdm*age2_w1 +gm*JOINT + am*DEFT + vm*VICT1 + qm*vicdif_binary
  + dpm*DEPT1
# intercepts
  M1 ~ im*1
  M2 ~ 0*1
  dSB ~ iml*1
  gender ~ id*1
  age2_w1 ~ ivd*1
  JOINT ~ ig*1
  DEFT ~ ia*1
  VICT1 ~ iv*1
  vicdif_binary ~ iq*1
  DEPT1 ~ idep*1
# (co)variances latent variables
  M2 ~~ 0*M2   
 dSB ~~ dSB 
  M1 ~~ M1
  
# between variables      
  M1 ~~ gender + age2_w1 + JOINT + DEFT + VICT1 + vicdif_binary + DEPT1
  gender ~~ gender + age2_w1 + JOINT + DEFT + VICT1 + vicdif_binary + DEPT1
  age2_w1 ~~ age2_w1 + JOINT + DEFT + VICT1 + vicdif_binary + DEPT1
  JOINT ~~ JOINT + DEFT + VICT1 + vicdif_binary + DEPT1
  DEFT ~~ DEFT + VICT1 + vicdif_binary + DEPT1
  VICT1 ~~ VICT1 + vicdif_binary + DEPT1
  vicdif_binary ~~ vicdif_binary + DEPT1
# Defined parameters  
  mdl := iml + im*bm + id*dm +ivd*vdm +ig*gm + ia*am  +iv*vm + iq*qm + idep*dpm'

modelEXTSOL_fit <- sem(modelEXTSOL, data = svdat, effect.coding=T, estimator="MLR", cluster="classID", missing = "fiml", fixed.x = FALSE)
summary(modelEXTSOL_fit, standardized = T, fit.measures = T, rsquare = T)

# Extract variance of latent variable dSB
dSB_var <- parameterEstimates(modelEXTSOL_fit) %>%
  filter(op == "~~", lhs == "dSB", rhs == "dSB") %>%
  pull(est)

# Then compute SD
dSB_sd <- sqrt(dSB_var)

# Grab unstandardized regression paths to dSB
unstd <- parameterEstimates(modelEXTSOL_fit) %>%
  filter(op == "~", lhs == "dSB", rhs %in% c("gender", "JOINT", "DEFT", "vicdif_binary"))

# Compute std.y
unstd$std.y <- unstd$est / dSB_sd

# View table
unstd %>% select(lhs, rhs, est, std.y, se, pvalue)


modelEXTSOLint <- '
 # measurement models
  M1 =~ m1*EXTSOL
  M2 =~ m1*EXTSOL2
  dSB =~ 1*M2
# regression models
  M2 ~ 1*M1 # Regression of M2 on M1
  dSB ~ bm*M1 + dm*gender + vdm*age2_w1 +gm*JOINT + am*DEFT + vim*  VICT1 +  qm*vicdif_binary + jm*joinint + bdm*bdefint + dpm*DEPT1
# intercepts
  M1 ~ im*1
  M2 ~ 0*1
  dSB ~ iml*1
  gender ~ id*1
  age2_w1 ~ ivd*1
  JOINT ~ ig*1
  DEFT ~ ia*1
  joinint ~ ij*1
  bdefint ~ ibd*1
  vicdif_binary ~ iq*1
  VICT1 ~ ivi*1
  DEPT1 ~ idep*1
# (co)variances latent variables
  M2 ~~ 0*M2   
 dSB ~~ dSB 
  M1 ~~ M1
  
# between variables      
  M1 ~~ gender + age2_w1 + JOINT + DEFT  + joinint + bdefint  +   VICT1 + vicdif_binary + DEPT1
  gender ~~ gender + age2_w1 + JOINT + DEFT + joinint + bdefint  +   VICT1 + vicdif_binary+ DEPT1
  age2_w1 ~~ age2_w1 + JOINT + DEFT  + joinint + bdefint +   VICT1 + vicdif_binary + DEPT1
  JOINT ~~ JOINT + DEFT  + joinint + bdefint +   VICT1 + vicdif_binary + DEPT1
  DEFT ~~ DEFT + joinint + bdefint+   VICT1  + vicdif_binary + DEPT1
  joinint ~~ joinint + bdefint +   VICT1 + vicdif_binary + DEPT1
   bdefint ~~ bdefint +   VICT1 + vicdif_binary + DEPT1
     VICT1 ~~   VICT1 + vicdif_binary + DEPT1
   vicdif_binary ~~ vicdif_binary + DEPT1
# Defined parameters  

  mdl           := iml + im*bm + id*dm  +ig*gm + iq*qm + ia*am  + jm*ij + ivi*vim + idep*dpm + ibd*bdm 
  mdldefdecr    := iml + im*bm + id*dm  +ig*gm                  + jm*ij + ivi*vim
  mdldefincr    := iml + im*bm + id*dm  +ig*gm + iq*qm          + jm*ij + ivi*vim 
  mdlnondefdecr := iml + im*bm + id*dm  +ig*gm                  + jm*ij + ivi*vim 
  mdlnondefincr := iml + im*bm + id*dm  +ig*gm + iq*qm          + jm*ij + ivi*vim 
 
  defdecr       := mdldefdecr +  am + qm + bdm #the effect while moving effect of non-significant covariates
  defincr       := mdldefincr   + am 
  nondefdecr    := mdlnondefdecr   + qm 
  nondefincr    := mdlnondefincr'


modelEXTSOLint_fit <- sem(modelEXTSOLint, data = svdat, effect.coding=T, estimator="MLR", cluster="classID", missing = "fiml", fixed.x = FALSE)
summary(modelEXTSOLint_fit, standardized = T, fit.measures = T, rsquare = T)
parameterestimates(modelEXTSOLint_fit)
standardizedsolution(modelEXTSOLint_fit)

anova(modelEXTSOL_fit, modelEXTSOLint_fit)

anova(modelHLPLSint_fit, modelHLPLS_fit)


unstd_beta <- parameterEstimates(modelEXTSOLint_fit) %>%
  filter(lhs == "dSB", op == "~", rhs == "gender") %>%
  pull(est)

# Step 2: Get SD of the dependent variable (dSB)
# NOTE: This assumes dSB is observed or derived correctly in your data
sd_dSB <- sd(lavPredict(modelEXTSOLint_fit)[, "dSB"], na.rm = TRUE)

# Extract unstandardized beta for JOINT and DEFT
estimates <- parameterEstimates(modelEXTSOLint_fit)

beta_joint <- estimates %>%
  filter(lhs == "dSB", op == "~", rhs == "JOINT") %>%
  pull(est)

beta_deft <- estimates %>%
  filter(lhs == "dSB", op == "~", rhs == "DEFT") %>%
  pull(est)

# Calculate SD of outcome variable (dSB)
dSB_scores <- lavPredict(modelEXTSOLint_fit)[, "dSB"]
sd_dSB <- sd(dSB_scores, na.rm = TRUE)

# Calculate stdy
stdy_joint <- beta_joint / sd_dSB
stdy_deft <- beta_deft / sd_dSB
stdy_gender <- unstd_beta / sd_dSB

stdy_gender
stdy_joint
stdy_deft

#now plot the standardized estimates

# Load required libraries
library(ggplot2)
library(showtext)

# Load Times New Roman font
font_add(family = "Times New Roman", regular = "times.ttf")
showtext_auto()

# Create the data
plot_data <- data.frame(
  Defended = factor(c("Defended", "Defended", "Non-defended", "Non-defended"),
                    levels = c("Non-defended", "Defended")),
  Victimization = factor(c("Decreased", "Stable/Increased", "Decreased", "Stable/Increased"),
                         levels = c("Stable/Increased", "Decreased")),
  Estimate = c(-0.169, 0.032, -0.119, -0.101),
  CI_low = c(-0.308, -0.082, -0.256, -0.220),
  CI_high = c(-0.030, 0.147, 0.019, 0.018)
)

# Create the plot
ggplot(plot_data, aes(x = Defended, y = Estimate, shape = Victimization)) +
  geom_point(position = position_dodge(width = 0.5), size = 3, color = "black") +
  geom_errorbar(aes(ymin = CI_low, ymax = CI_high),
                width = 0.1,
                position = position_dodge(width = 0.5),
                color = "black") +
  scale_shape_manual(values = c(16, 1)) +  # Solid circle and open circle
  theme_classic(base_family = "Times New Roman", base_size = 12) +
  labs(
    x = "Defended Status",
    y = "Change in Belief in External Solution",
    shape = "Victimization Change"
  ) +
  theme(
    legend.position = "top",
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 11),
    text = element_text(size = 12, family = "Times New Roman")
  )


#unconditional change
modelINTSOLunc <- '
 # measurement models
  M1 =~ m1*INTSOL
  M2 =~ m1*INTSOL2
  dSB =~ 1*M2
  
# regression models
  M2 ~ 1*M1 # Regression of M2 on M1
  dSB ~ bm*M1 
  
# intercepts
  M1 ~ im*1
  M2 ~ 0*1
  dSB ~ iml*1

# (co)variances latent variables
  M2 ~~ 0*M2   
 dSB ~~ dSB 
  M1 ~~ M1
  
# Defined parameters  
  mdl := iml + im*bm '

modelINTSOLunc_fit <- sem(modelINTSOLunc, data = svdat, effect.coding=T, estimator="MLR", cluster="classID", missing = "fiml", fixed.x = FALSE)
summary(modelINTSOLunc_fit, standardized = T, fit.measures = T, rsquare = T)


#Model 2
modelINTSOL <- '
 # measurement models
  M1 =~ m1*INTSOL
  M2 =~ m1*INTSOL2
  dSB =~ 1*M2
# regression models
  M2 ~ 1*M1 # Regression of M2 on M1
  dSB ~ bm*M1 + dm*gender + vdm*age2_w1 +gm*JOINT + am*DEFT + vm*VICT1 + qm*vicdif_binary
  + dpm*DEPT1
# intercepts
  M1 ~ im*1
  M2 ~ 0*1
  dSB ~ iml*1
  gender ~ id*1
  age2_w1 ~ ivd*1
  JOINT ~ ig*1
  DEFT ~ ia*1
  VICT1 ~ iv*1
  vicdif_binary ~ iq*1
  DEPT1 ~ idep*1
# (co)variances latent variables
  M2 ~~ 0*M2   
 dSB ~~ dSB 
  M1 ~~ M1
  
# between variables      
  M1 ~~ gender + age2_w1 + JOINT + DEFT + VICT1 + vicdif_binary + DEPT1
  gender ~~ gender + age2_w1 + JOINT + DEFT + VICT1 + vicdif_binary + DEPT1
  age2_w1 ~~ age2_w1 + JOINT + DEFT + VICT1 + vicdif_binary + DEPT1
  JOINT ~~ JOINT + DEFT + VICT1 + vicdif_binary + DEPT1
  DEFT ~~ DEFT + VICT1 + vicdif_binary + DEPT1
  VICT1 ~~ VICT1 + vicdif_binary + DEPT1
  vicdif_binary ~~ vicdif_binary + DEPT1
# Defined parameters  
  mdl := iml + im*bm + id*dm +ivd*vdm +ig*gm + ia*am  +iv*vm + iq*qm + idep*dpm'

modelINTSOL_fit <- sem(modelINTSOL, data = svdat, effect.coding=T, estimator="MLR", cluster="classID", missing = "fiml", fixed.x = FALSE)
summary(modelINTSOL_fit, standardized = T, fit.measures = T, rsquare = T)

# Extract variance of latent variable dSB
dSB_var <- parameterEstimates(modelINTSOL_fit) %>%
  filter(op == "~~", lhs == "dSB", rhs == "dSB") %>%
  pull(est)

# Then compute SD
dSB_sd <- sqrt(dSB_var)

# Grab unstandardized regression paths to dSB
unstd <- parameterEstimates(modelINTSOL_fit) %>%
  filter(op == "~", lhs == "dSB", rhs %in% c("gender", "JOINT", "DEFT", "vicdif_binary"))

# Compute std.y
unstd$std.y <- unstd$est / dSB_sd

# View table
unstd %>% select(lhs, rhs, est, std.y, se, pvalue)


modelINTSOLint <- '
 # measurement models
  M1 =~ m1*INTSOL
  M2 =~ m1*INTSOL2
  dSB =~ 1*M2
# regression models
  M2 ~ 1*M1 # Regression of M2 on M1
  dSB ~ bm*M1 + dm*gender + vdm*age2_w1 +gm*JOINT + am*DEFT + vim*  VICT1 +  qm*vicdif_binary + jm*joinint + bdm*bdefint + dpm*DEPT1
# intercepts
  M1 ~ im*1
  M2 ~ 0*1
  dSB ~ iml*1
  gender ~ id*1
  age2_w1 ~ ivd*1
  JOINT ~ ig*1
  DEFT ~ ia*1
  joinint ~ ij*1
  bdefint ~ ibd*1
  vicdif_binary ~ iq*1
  VICT1 ~ ivi*1
  DEPT1 ~ idep*1
# (co)variances latent variables
  M2 ~~ 0*M2   
 dSB ~~ dSB 
  M1 ~~ M1
  
# between variables      
  M1 ~~ gender + age2_w1 + JOINT + DEFT  + joinint + bdefint  +   VICT1 + vicdif_binary + DEPT1
  gender ~~ gender + age2_w1 + JOINT + DEFT + joinint + bdefint  +   VICT1 + vicdif_binary+ DEPT1
  age2_w1 ~~ age2_w1 + JOINT + DEFT  + joinint + bdefint +   VICT1 + vicdif_binary + DEPT1
  JOINT ~~ JOINT + DEFT  + joinint + bdefint +   VICT1 + vicdif_binary + DEPT1
  DEFT ~~ DEFT + joinint + bdefint+   VICT1  + vicdif_binary + DEPT1
  joinint ~~ joinint + bdefint +   VICT1 + vicdif_binary + DEPT1
   bdefint ~~ bdefint +   VICT1 + vicdif_binary + DEPT1
     VICT1 ~~   VICT1 + vicdif_binary + DEPT1
   vicdif_binary ~~ vicdif_binary + DEPT1
# Defined parameters  
  mdl := iml + im*bm + id*dm +ivd*vdm +ig*gm + ia*am  + jm*ij + bdm*ibd + ivi*vim + iq*qm +idep*dpm'

modelINTSOLint_fit <- sem(modelINTSOLint, data = svdat, effect.coding=T, estimator="MLR", cluster="classID", missing = "fiml", fixed.x = FALSE)
summary(modelINTSOLint_fit, standardized = T, fit.measures = T, rsquare = T)


unstd_beta <- parameterEstimates(modelINTSOLint_fit) %>%
  filter(lhs == "dSB", op == "~", rhs == "gender") %>%
  pull(est)

# Step 2: Get SD of the dependent variable (dSB)
# NOTE: This assumes dSB is observed or derived correctly in your data
sd_dSB <- sd(lavPredict(modelINTSOLint_fit)[, "dSB"], na.rm = TRUE)

# Extract unstandardized beta for JOINT and DEFT
estimates <- parameterEstimates(modelINTSOLint_fit)

beta_joint <- estimates %>%
  filter(lhs == "dSB", op == "~", rhs == "JOINT") %>%
  pull(est)

beta_deft <- estimates %>%
  filter(lhs == "dSB", op == "~", rhs == "DEFT") %>%
  pull(est)

# Calculate SD of outcome variable (dSB)
dSB_scores <- lavPredict(modelINTSOLint_fit)[, "dSB"]
sd_dSB <- sd(dSB_scores, na.rm = TRUE)

# Calculate stdy
stdy_joint <- beta_joint / sd_dSB
stdy_deft <- beta_deft / sd_dSB
stdy_gender <- unstd_beta / sd_dSB

stdy_gender
stdy_joint
stdy_deft



