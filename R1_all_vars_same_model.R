
#Model 2
modelSB <- '
 # measurement models SB
  M1 =~ m1*SBLAME
  M2 =~ m1*SBLAME2
  dSB =~ 1*M2
  H1 =~ h1*HLPLS
  H2 =~ h1*HLPLS2
  dHL =~ 1*H2
  E1 =~ e1*EXTSOL
  E2 =~ e1*EXTSOL2
  dEX =~ 1*E2
  I1 =~ i1*INTSOL
  I2 =~ i1*INTSOL2
  dIN =~ 1*I2
# regression models
  M2 ~ 1*M1 # Regression of M2 on M1
  H2 ~ 1*H1 # Regression of M2 on M1
  E2 ~ 1*E1 # Regression of M2 on M1
  I2 ~ 1*I1 # Regression of M2 on M1
  
  
  dSB ~ bm*M1 + dm*gender + vdm*age2_w1 +gm*JOINT + am*DEFT + vm*VICT1 + qm*vicdif_binary
  + dpm*DEPT1
  
  dHL ~ bh*H1 + dh*gender + vdh*age2_w1 +gh*JOINT + ah*DEFT + vh*VICT1 + qh*vicdif_binary
  + dph*DEPT1
  
  dEX ~ be*E1 + de*gender + vde*age2_w1 +ge*JOINT + ae*DEFT + ve*VICT1 + qe*vicdif_binary
  + dpe*DEPT1
  
  dIN ~ bi*I1 + di*gender + vdi*age2_w1 +gi*JOINT + ai*DEFT + vi*VICT1 + qi*vicdif_binary
  + dpi*DEPT1
  
# intercepts
  M1 ~ im*1
  M2 ~ 0*1
  dSB ~ iml*1
  
  H1 ~ ih*1
  H2 ~ 0*1
  dHL ~ ihl*1
  
  E1 ~ ie*1
  E2 ~ 0*1
  dEX ~ iel*1
  
  
  I1 ~ ii*1
  I2 ~ 0*1
  dIN ~ iil*1
  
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
  
  
  H2 ~~ 0*H2   
  dHL ~~ dHL 
  H1 ~~ H1
  
  E2 ~~ 0*E2   
  dEX ~~ dEX 
  E1 ~~ E1
  
  I2 ~~ 0*I2   
  dIN ~~ dIN 
  I1 ~~ I1
  
  
  dEX ~~ dIN + dHL + dSB
  dIN ~~ dHL + dSB
  dHL ~~  dSB
  
# between variables      
  M1 ~~ gender + age2_w1 + JOINT + DEFT + VICT1 + vicdif_binary + DEPT1
  gender ~~ gender + age2_w1 + JOINT + DEFT + VICT1 + vicdif_binary + DEPT1
  age2_w1 ~~ age2_w1 + JOINT + DEFT + VICT1 + vicdif_binary + DEPT1
  JOINT ~~ JOINT + DEFT + VICT1 + vicdif_binary + DEPT1
  DEFT ~~ DEFT + VICT1 + vicdif_binary + DEPT1
  VICT1 ~~ VICT1 + vicdif_binary + DEPT1
  vicdif_binary ~~ vicdif_binary + DEPT1
  
  
# Defined parameters  
  mdl := iml + im*bm + id*dm +ivd*vdm +ig*gm + ia*am  +iv*vm + iq*qm + idep*dpm
  hdl := ihl + ih*bh + id*dh +ivd*vdh +ig*gh + ia*ah  +iv*vh + iq*qh + idep*dph
  edl := iel + ie*be + id*de +ivd*vde +ig*ge + ia*ae  +iv*ve + iq*qe + idep*dpe
  idl := iil + ii*bi + id*di +ivd*vdi +ig*gi + ia*ai  +iv*vi + iq*qi + idep*dpi'

modelSB_fit <- sem(modelSB, data = svdat, effect.coding=T, estimator="MLR", cluster="classID", missing = "fiml", fixed.x = FALSE)
summary(modelSB_fit, standardized = T, fit.measures = T, rsquare = T)
