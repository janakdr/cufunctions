#' internal cufunction to do dredge work, called by cucox, culinreg, culogist, curepmeas
#' @keywords internal
cu_dredge = function(dredobj, ifzeroint=F,nmodshow=16,usemod=1,fromic=F)
{
  # cat("\nafter dredge")
  nvar = length(dredobj)-6  +ifelse(ifzeroint,1,0) #always 6?
  printmax = min(nrow(dredobj), nmodshow)
  if (usemod>printmax) usemod=1
  i01 = ifelse(ifzeroint,0,1); ib = i01+1; ie = i01+nvar
  dredvars = names(dredobj[usemod,ib:ie])  # names returns NULL if nvar=1
  # print(dredvars)
  for (i in length(dredvars):1) {
    if (is.na(dredobj[usemod,(i+i01)])) dredvars = dredvars[-i]
  }
  if (length(dredvars) == 0)
    warning("dredge ended with NULL model. No good??")
  # print(dredvars)
  if (fromic) return(dredvars)

  print(dredobj[1:printmax,]) # always prints preamble with "call" and footnote about ranking
  npz = dredobj[usemod,nvar+2]; loglz = dredobj[usemod,nvar+3]
  nonesimp = T; ch123 = c("st","nd","rd")
  for (ir in 1:printmax) {
    np1 = dredobj[ir,nvar+2]; logl1 = dredobj[ir,nvar+3]
    if (np1 < npz) {
      if (nonesimp) {
        nonesimp = F
        cat("\n\nLikelihood ratio (LR) tests of chosen ",ifelse(usemod==1,"top",
                                                                ifelse(usemod==2,"2nd",ifelse(usemod==3,"3rd",paste(usemod,"th best",sep="")))),
            " model #",rownames(dredobj[usemod]), " (assuming nesting of smaller models)",sep="")
      }
      twolr = 2*(loglz-logl1); ndf = npz-np1
      pvalchi = 1-pchisq(twolr,ndf); ir1 = ir %% 10
      cat("\nvs ",ir,ifelse((ir<10 || ir>20) && (ir1>0 && ir1<=3), 
                  ch123[ir1], "th")," best #",rownames(dredobj[ir]),
          ": LR, degf, \u03C7\u00B2 p-value ",
          signif(twolr,3),", ",ndf,", ",cu_pval9(pvalchi),sep="")
    }
  }
  return(dredvars)
}