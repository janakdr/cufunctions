#' Volcano plot of omics output with multiple comparison group pairs
#'
#' @param dsomics data frame from cuomics
#' @param gpairs list of group pairs to be compared
#' @param xdash =0.5 (default) to locate dashed vertical lines
#' @param psig =0.05 (default) for p-value threshold of interest
#' @param psigmin =0.2 (default) for upper limit of p-values to display
#' @param pfactor =1 (default) for factor to divide psig by for multiple comparison correction
#' @param foldmin =NULL (default) for left end of log2(FoldChange) (usually set to -2)
#' @param foldmax =NULL (default) for right end of log2(FoldChange) (usually set to 2)
#' @param ylim =5 (default) for upper limit of graph (-log10(pval))
#' @param titlend ending string for plot title (default "Volcano Plot")
#' @param ftype =NULL(default)/eps/pdf/jpg/jpeg/tiff/png/emf for output file type
#' @param fname =NULL(default) or set to prefix for output file name
#' @param fscale =NULL(default) or set to numerical value for scale
#' @param fwidth =NULL(default) or set to output file width
#' @param fheight =NULL(default) or set to output file height
#' @param dpi =300 (default) or set to desired resolution in dpi
#' @param remove elements to remove from plot
#' @param suff =NULL suffix for file name
#' @examples
#' cuvolcomic(omict, c("lean","obese","lean","overwt","obese","overwt"))
#' @returns Called to produce multiple volcano plots. Returns
#'   invisible \code{NULL}.
#' @export
cuvolcomic = function(dsomics, gpairs, xdash=0.5, psig = 0.05, psigmin = 0.2, pfactor=1, 
                  foldmin=NULL, foldmax=NULL, ylim=5, titlend="Volcano Plot",
                  ftype=NULL,fname=NULL,fscale=NULL,fwidth=NULL,
                  fheight=NULL, dpi=300, remove=NULL, suff=NULL) {
  cuf_apply_defaults(match.call(), environment())
  locategp = function(namegp) {
    teststr = paste(namegp,"_M",sep=""); lenv = nchar(teststr)
    for (jc in 2:ncolom) {
      #cat("\n",jc,substr(colnames(dsomics)[jc],1,lenv),"")
      if (substr(colnames(dsomics)[jc],1,lenv) == teststr) return(jc)
    }
    stop(teststr," not found in dsomics. Check and rerun")
  }
  locatepv = function() {
    teststr = paste(gp1,"vs",gp2,sep=""); teststsp = paste(gp1,".vs.",gp2,sep="")
    teststs = paste(gp2,"vs",gp1,sep=""); teststsq = paste(gp2,".vs.",gp1,sep="")
    #cat ("\n'",teststr,"'",teststsp,"'",sep="")
    for (jc in ncolom:2) { # loop backwards since p-values are at end
      colnam = colnames(dsomics)[jc]
      if ((colnam==teststr) || (colnam==teststsp) ||
          (colnam==teststs) || (colnam==teststsq)) return(jc)
      #cat("\n",jc,"'",colnames(dsomics)[jc],"'")
    }
    stop(teststr," not found in dsomics. Tell Sekhar")
  }
  nvars = nrow(dsomics); ncolom = ncol(dsomics)
  ds = data.frame(A = dsomics[,1], stringsAsFactors = F)
  nvolc = length(gpairs)/2
  if (2*nvolc != length(gpairs)) stop("List of group pairs is",length(gpairs),
                                     ". Must be even")
  for (jvolc in 1:nvolc) {
    gp1 = trimws(gpairs[2*jvolc-1]); gp2 = trimws(gpairs[2*jvolc])
    jgp1 = locategp(gp1); jgp2 = locategp(gp2); jpv = locatepv()
    namepval = paste(gp1,"vs",gp2)
    #ds$C= dsomics[,jpv]
    for (iv in 1:nvars) {
      val1 = suppressWarnings(as.numeric(dsomics[iv,jgp1]))
      val2 = suppressWarnings(as.numeric(dsomics[iv,jgp2]))
      pv=ifelse(grepl("ns",dsomics[iv,jpv]), 1, suppressWarnings(as.numeric(dsomics[iv,jpv])))
      if (is.na(val1) || is.na(val2) || is.na(pv) || val1<=0 || val2<=0) {
        message(namepval,":",ds[iv,1]," bad:",
            dsomics[iv,jgp1],dsomics[iv,jgp2],dsomics[iv,jpv])
        rat = 1; pv = 1
      }
      else rat = val2/val1 
      ds[iv,2] = rat; ds[iv,3] = pv
    }
    if (jvolc==1) colnames(ds) = c("varnam","fold","pval")
    # print(ds)
    volc = cuvolcano(ds,xdash=0.5, psig = psig, pfactor=pfactor, 
           foldmin=foldmin, foldmax=foldmax,
           psigmin = psigmin, ylim=ylim, title = paste(namepval,titlend))
    # print(volc)
    cu_plout(volc,"volcano", suff=suff, ftype=ftype, fname=fname, scale=fscale,
    width=fwidth, height=fheight, dpi=dpi, remove=remove)
  }
 }
