#' Analyzes multiple outcomes by specified function name
#' @param funcname "1way","2way","cov1way","cov2way","scatter","repmeasl","repmeasw"
#' @param dsgiven required: dataset
#' @param dnamf required: char-string name of first variable being analyzed
#' @param dnaml required: char-string name of last variable being analyzed
#' @param fnom = string as prefix for output file cuomics.csv
#' @param ... remaining arguments for chosen function
#' @return nothing
#' @examples
#' d <- tempdir()  # change to "." to write to current directory
#' attach(NEJM)
#' cuomics("1way", NEJM, "tcstudy", "hcchange", file.path(d, "tchc1w"), Diet)
#' cuomics("2way", NEJM, "tcstudy", "hcchange", file.path(d, "tchc2w"), Diet, sex)
#' cuomics("repmeas", delong, "TC", "TG", "Diet","sex",idnam="Subj", file.path(d, "tctgrep"))
#' # TODO(sekhar): fix these examples, they hit "stop" case below
#' \dontrun{
#' cuomics("cov1way", NEJM, "tcstudy", "hcchange", file.path(d, "tchccov1"), tcpre, Diet)
#' cuomics("cov2way", NEJM, "tcstudy", "hcchange", file.path(d, "tchccov2"), tcpre, Diet, sex)
#' cuomics("scatter", NEJM, "tcstudy", "hcchange", file.path(d, "tchcscat"), tcpre)
#' cuomics("linreg", NEJM, "tcstudy", "hcchange", file.path(d, "tchcscat"), "tcpre+tgpre+hcpre+sex")
#' }
#' detach(NEJM)
#' }
#' @export
cuomics = function(funcname, dsgiven, dnamf, dnaml, fnom, ...)
{
  cuf_apply_defaults(match.call(), environment())
  funcpos = c("1way", "2way","cov1way","cov2way","scatter","linreg","repmeas")
  if (!is.character(funcname)) stop ("function name must be in quotes")
  funcname = trimws(funcname)
  if (substr(funcname,1,2)=="cu") funcname = substr(funcname,3,10)
  ifun = 1; nfuncpos = length(funcpos)
  while (ifun<=nfuncpos) {
    if (funcname == funcpos[ifun]) break
    ifun = ifun+1
  }
  if (ifun > nfuncpos) stop ("function name <",funcname,
    "> no good.\nMust be one of ",funcpos[1]," ",funcpos[2]," ",funcpos[3],
    " ",funcpos[4]," ",funcpos[5]," ",funcpos[6]," ",funcpos[7])
  dnamf = trimws(dnamf); dnaml = trimws(dnaml)
  if (dnamf == dnaml) stop("\nfirst and last variables same:",
    '"',dnamf,'"  "',dnaml,'"\nIf only one, just run', funcname)
  rmwall = NULL # used by only repmeas
  fnom = paste(fnom,ifelse(fnom == "","","-"),"cuomics.csv",sep="")
  # print(fnom)
  locvar = c(); dnamfl = dnamf; ifbetw = F
  for (i in 1:length(dsgiven)) {
    dnamtrim = trimws(names(dsgiven[i]))
    # cat("\ndnamf,locvar:",dnamfl,",",locvar[1],">")
    if (ifbetw || (dnamtrim==dnamfl)) {
      if (!is.numeric(dsgiven[,i])) 
        message("Variable <",dnamtrim,"> non-numeric, so skipping\n")
      else if (is.null(locvar)) {locvar = c(i); dnamfl = dnaml }
      else locvar = c(locvar,i)
      ifbetw = T
      if (dnamtrim==dnaml) break # found dnaml, done
    }
  }
  if (!ifbetw) stop("No variable named <",dnamf,
                    "> Check and re-run", sep="")
  if (dnamtrim!=dnaml) stop("No variable named <",dnaml,
              "> after <",dnamf,"> Check and re-run\n", sep="")
  if (is.null(locvar)) stop("\nNo numeric variable from <",dnamf,
                    "> to <",dnaml,"> Check and re-run\n", sep="")
  if (length(locvar)==1) message("Running ",funcname," just once:",locvar[1])
  nvartodo = length(locvar)
  # cat("\nlocvar:"); print(locvar)
  # cat("\ni,nvartodo,locvar:",i,nvartodo,locvar)
  for (ivar in 1:nvartodo) {
    iloc = locvar[ivar]; depname = trimws(names(dsgiven[iloc]))
    if (ifun==1) repout = cu1way(dsgiven[,iloc], ..., depname=depname,fromic=T)
    else if (ifun==2) repout = cu2way(dsgiven[,iloc], ..., depname=depname,fromic=T)
    else if (ifun==3) repout = cucov1way(dsgiven[,iloc], ..., depname=depname,fromic=T)
    else if (ifun==4) repout = cucov2way(dsgiven[,iloc], ..., depname=depname,fromic=T)
    else if (ifun==5) repout = cuscatter(dsgiven[,iloc], ..., yname=depname,fromic=T)
    else if (ifun==6) repout = culinreg(dsgiven,depname, ..., fromic=T)
        # to understand: depname=depname at the end screws up arg list in linreg
    else if (ifun==nfuncpos) {
      repmret = curepmeas(dsgiven, depname, ..., rmwall=rmwall, fromic=T)
      repout = repmret[[1]]; rmwall = repmret[[2]]
      normvisit = repmret[[3]]; normway = repmret[[4]]
    }
    else stop("\nneed code for ifun=",ifun," '",funcname,"'",sep="")
    if (ivar==1) {
      lenrep = length(repout)
      repmat = matrix(nrow=nvartodo, ncol=lenrep)
      colnames(repmat) = names(repout)
      #repmat = repout
    }
    else 
      if (lenrep != length(repout)) 
        message(ivar," ",depname," has different size ",
            length(repout)," not ",lenrep)
    # print(repout); print(lenrep); print(repmat)
    # cat("\nrepmat:"); str(repmat); cat("\nrepout:"); str(repout)
    # for (j in 1:lenrep) repmat[ivar,j] = repout[j]
    repmat[ivar,] = repout; 
    # cat("\nrepmat:"); str(repmat)
    # print(repmat)
  }
  #print(repmat)
  if (ifun==nfuncpos) {
    if (is.null(repout)) message("No results. Only one visit?")
    else utils::write.csv(repmat,file=fnom, row.names=F)
    if (normvisit > 0) {
      filenorm = paste(normway,".",fnom,sep="")
      utils::write.csv(rmwall,file=filenorm, row.names=F)
      message("Transformed data in ",filenorm)
    }
  }
  else utils::write.csv(repmat, file=fnom, row.names=F)
}
