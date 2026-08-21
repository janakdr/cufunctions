#' internal cufunction to plot data by two factors
#' @importFrom rlang .data
#' @keywords internal
cu_plot2 = function(progname,depvar,group1,group2,nlev1,nlev2, g1order, g1name, depname, g2name, title,
                    plot="bar", linetype="n", linecolor="black", linesize=1,
                    letbar=NULL, ebars=4, dots=1, barcolor="black", barfill="group2",
                    pvdf=NULL,pvypos=NULL,pvstinc=NULL,pvlab="p",
                    pvprefix="p=", pvsize=NULL, pvnshide=T,pvtipl=NULL,
                    caption=NULL, legend="top", size=NULL, width=NULL, posd=NULL,
                    xangle=NULL, yangle=NULL, orientation="vertical",
                    binwfac=30, dotsize=NULL, dotshape=NULL, dotcolor=NULL, vscale="area",
                    theme="bw", yscale="none", fontfamily="sans",
                    yrange=NULL, ymin=NA, ymax=NA,
                    fontmain=NULL, fontxname=NULL, fontyname=NULL, 
                    fontxticks=NULL, fontyticks=NULL,
                    axiscolor=NULL, tickcolor=NULL, axisthick=NULL, tickthick=NULL,
                    ticklength=NULL, xticks.by=NULL, yticks.by=NULL, 
                    titlejust="center", legheadsize=12, legtextsize = 10,
                    ftype=NULL,fname=NULL,fscale=NULL,fwidth=NULL,
                    fheight=NULL, dpi=300, remove=NULL, suff=NULL) {
  barntoxm = function(barno) {
    ig = (barno-1)%/%nlev2; jg = (barno-1)%%nlev2 #; cat("\nig,jg:",ig,jg)
    return((barno-1)%/%nlev2 + 0.55 + ((barno-1)%%nlev2 +0.5) * 0.9/nlev2)
  }
  df = stats::na.omit(data.frame(depvar, group1, group2))
  depvar = df[,1]; group1 = df[,2]; group2 = df[,3]
  # Bars sit on the full group1*group2 grid (see barntoxm below), so give every
  # absent combination one all-NA row. Without it ggplot dodges the bars that
  # remain into the empty slots: a group missing its first level shifts left and
  # the gap comes out on the right. The NA row draws nothing but holds the slot,
  # and keeps letbar (also full grid) lined up with the bars.
  ncells = table(group1, group2); nomiss = which(ncells==0)
  ifpres2 = as.vector(ncells) > 0  # group2 slowest, to match letbat below
  if (length(nomiss) > 0) {
    dfpad = data.frame(rep(NA_real_,length(nomiss)),
             factor(rownames(ncells)[row(ncells)[nomiss]], levels=levels(group1)),
             factor(colnames(ncells)[col(ncells)[nomiss]], levels=levels(group2)))
    names(dfpad) = names(df); df = rbind(df, dfpad)
  }
  # print(colnames(df)); print(df)
  # colnames(df) = c(g1name,depname); print(df)
  # try to use dsnomiss
  # print(df)
  binwidth = ifelse((rang=max(depvar)-min(depvar))>0,rang/binwfac,1)
#  setting binwidth avoids the warning msg about default being 1/30
#  cat("binwidth ",binwidth,"\n")
#  if (is.null(dotsize)) dotsize = ifelse(plot=="rod",0.35,0.7)
  if (is.null(pvtipl)) pvtipl = 0.005
  if (plot=="box") title=paste(title,"\n Box Plots")
  else {
    if (ebars==1) {addon="mean_sd"; title=paste(title,"\n Mean +/- S.D.")}
    if (ebars==2) {addon="mean_se"; title=paste(title,"\n Mean +/- S.E.")}
    if (ebars==3) {addon="mean_ci"; title=paste(title,"\n Mean and 95% CL")}
    if (ebars==4) {addon="median_q1q3"; title=paste(title,"\n Median and IQR")}
  }
  # Error bars are placed at the coordinates barntoxm() defines, which is also
  # what the p-value brackets use. Letting ggpubr's add= layer position them
  # instead makes each layer re-derive its own dodge offsets from whichever
  # groups survive its summary: absent combinations drop out before the
  # position adjustment runs, and the rest slide left. Explicit x removes the
  # dependence on the summary, and matches ggpubr exactly when nothing is absent.
  ebdf = NULL; addctr = ifelse(ebars==4,"median","mean")
  if (plot=="bar" && ebars>=1 && ebars<=4 &&
      nlevels(group1)==nlev1 && nlevels(group2)==nlev2) {
    g1lv = levels(group1); g2lv = levels(group2)
    for (i1 in 1:nlev1) for (i2 in 1:nlev2) {
      vals = depvar[group1==g1lv[i1] & group2==g2lv[i2]]
      vals = vals[!is.na(vals)]
      if (length(vals)==0) next
      if (ebars==4) {
        ctr = stats::median(vals)
        lo = stats::quantile(vals,0.25,names=F); hi = stats::quantile(vals,0.75,names=F)
      }
      else {
        ctr = mean(vals); sdv = stats::sd(vals); if (is.na(sdv)) sdv = 0
        half = switch(ebars, sdv, sdv/sqrt(length(vals)),
                 stats::qt(0.975,max(1,length(vals)-1))*sdv/sqrt(length(vals)))
        lo = ctr-half; hi = ctr+half
      }
      ebdf = rbind(ebdf, data.frame(xnum=barntoxm((i1-1)*nlev2+i2),
                                    ctr=ctr, lo=lo, hi=hi, group2=g2lv[i2]))
    }
    if (!is.null(ebdf)) ebdf$group2 = factor(ebdf$group2, levels=g2lv)
  }
  ebwidth = 0.1/nlev2   # cap width ggpubr's own error bars use, so they match
  #letbar = c("a","b","c","d","e","f"); print(letbar)
  if (is.null(dotsize)) dotsize = ifelse(is.null(yrange),0.8,0.3+0.005*yrange)
  if (is.null(dotshape)) dotshape = c(4,5,3,6,8,2,0,1,4,5,3,6,8,2,0,1)
  else if (length(dotshape) != nlev2) {
    message("dotshape no good: ",dotshape,". Need to specify ",nlev2)
    dotshape = c(4,5,3,6,8,2,0,1,4,5,3,6,8,2,0,1)
  }
  # dotshape doesn't do anything except with dots=1 (jitter)
  # if (is.null(dotshape)) dotshape = 5
  #https://www.datanovia.com/en/blog/ggplot-point-shapes-best-tips/
  # ifdotcolor = FALSE # not used so far
  # if (is.null(barfill) || barfill=="colors") {barcolor = "group1"; barfill = "group1"} #NG 
  # else if (barfill=="white") barcolor="black"  # ; ifdotcolor = TRUE}
  # else barcolor = barfill
  #if (is.null(dotcolor)) dotcolor = "white"
  if (is.null(fontmain)) fontmain=c(14,"bold","black")
  if (is.null(fontxname)) fontxname=c(12,"bold","black")
  if (is.null(fontyname)) fontyname=c(12,"bold","black") 
  if (is.null(fontxticks)) fontxticks=c(12,"bold","black")
  if (is.null(fontyticks)) fontyticks=c(12,"bold","black")
  if (is.null(axiscolor)) axiscolor="black"
  if (is.null(tickcolor)) tickcolor="black"
  if (is.null(axisthick)) axisthick=0.5
  if (is.null(tickthick)) tickthick=0.5
  if (is.null(ticklength)) ticklength=1
  # https://stackoverflow.com/questions/62350554/r-geom-jitter-mixes-symbols-from-two-factor-categories
  # https://statdoe.com/barplot-for-two-factors-in-r/
  # addon specifies mean/median bar and SD/SE/CL/IQR
  # fill is 2nd factor to split by; color is to use different colors?
  # position_dodge specifies width of each bar
  # lab.hjust is to move letbar text left (>0) or right (<0)
  # alpha makes bars transparent (0 to 1)
  # unclear from ? ggbarplot:
  # size (e.g.: size = 1). change the size of points and outlines.
  # width between 0 and 1 specifying box width.
  # facet.by character vector, of length 1 or 2, specifying grouping variables for faceting the plot into multiple panels. Should be in the data.
  # panel.labs a list of one or two character vectors to modify facet panel labels. 
  # short.panel.labs logical value. Default is TRUE. If TRUE, create short labels for panels by omitting variable names
  if (plot=="bar") {
    if (is.null(posd)) posd=0.9
    if (dots==0) 
      p = ggbarplot(df,x="group1",y="depvar",add = addctr,
                    add.params=list(binwidth=binwidth,dotsize=dotsize),
                    color="group2", fill="group2", label=letbar, order=g1order,
                    xlab=g1name, ylab=depname, legend=legend, na.rm=F,
                    size=size, width=width, orientation=orientation, yscale=yscale,
                    position = position_dodge(width=posd),
                    lab.hjust=0.4) + #lab.vjust=c(1,-0.4,1,1,1,1) need to deal with -ve bars
      scale_x_discrete(drop=F)+scale_fill_discrete(drop=F)
    else if(dots==1) { # separate dotplot leads to 2nd legend
      p = ggpubr::ggbarplot(df,x="group1",y="depvar",add = addctr,
                    add.params=list(binwidth=binwidth,dotsize=dotsize),
                    color=barcolor, fill="group2", label=letbar, order=g1order,
                    xlab=g1name, ylab=depname, legend=legend, na.rm=F,
                    size=size, width=width, orientation=orientation, yscale=yscale,
                    position = position_dodge(width=posd),
                    lab.hjust=0.4) + #lab.vjust=c(1,-0.4,1,1,1,1) need to deal with -ve bars
        scale_x_discrete(drop=F)+scale_fill_discrete(drop=F) +
      ggplot2::geom_jitter(aes(x=.data$group1,y=.data$depvar,fill=.data$group2, shape=.data$group2),
                    size=dotsize, color = "black", stroke=1.5,
                    position = position_jitterdodge(dodge.width=posd,
                                                    jitter.width=0.4,jitter.height=0)) +
        scale_shape_manual(values = dotshape)
      #                    position = position_dodge(width=0.5),
      #                     width=0.01, shape=4, size=2, stroke=2)
      #p <- p + geom_point(position = position_jitterdodge(), alpha=0.3)
      #p <- p + geom_point(aes(color="group2"),position = "jitter",width=0.0, shape=4, size=2, stroke=2, alpha=0.3)
    }
    else { # dots > 1 bin points, separate dotplot leads to 2nd legend
      addon=c(addctr, "dotplot",binwidth=binwidth,dotsize=dotsize,dotshape=dotshape)
      #cat ("\nbinwidth",binwidth)
      p = ggpubr::ggbarplot(df,x="group1",y="depvar",add = addon,
                            add.parms=list(binwidth=binwidth,dotsize=dotsize,dotshape=dotshape),
                            color=barcolor, fill="group2", label=letbar, order=g1order,
                            xlab=g1name, ylab=depname, legend=legend, na.rm=F,
                            size=size, width=width,
                            position = position_dodge(width=posd),
      lab.hjust=0.4) + #lab.vjust=c(1,-0.4,1,1,1,1) need to deal with -ve bars
        scale_x_discrete(drop=F)+scale_fill_discrete(drop=F)
    }
    #cu_plout(p); p
    # cat("\nbefore ggbar")
    #add.parms must say dotsize but fill not dotfill; can't change shape
    # no good geom_point(shape = dotshape, color=dotcolor, size=dotsize)
    #, position = position_dodge(width=posd) # this makes CLD go to bottom of -ve bars
    #print(dotshape)
    # seems not to work with dotplot
    #if (!is.null(dotshape)) p <- p + scale_shape_manual(values = c(18,18,18))
    #if (ifdotcolor) p <- p + scale_fill_manual(values = c("red","green","blue"))
    #cat("after ggbar,pvypos,pvlab,pvnshide,pvtipl,pvdf",
    #    pvypos,pvlab,pvnshide,pvtipl,"\n"); print(pvdf)
    # from ? stat_pvalue_manual
    # first two columns with x-coords of L/R of brackets. Default "group1"/"group2"
    # bracket.nudge.y	Vertical adjustment to nudge brackets by
    if (!is.null(ebdf)) {  # see the note where ebdf is built
      if (dots==0) p <- p + ggplot2::geom_errorbar(data=ebdf, inherit.aes=FALSE,
            aes(x=.data$xnum, ymin=.data$lo, ymax=.data$hi, colour=.data$group2),
            width=ebwidth, show.legend=FALSE)
      else p <- p + ggplot2::geom_errorbar(data=ebdf, inherit.aes=FALSE,
            aes(x=.data$xnum, ymin=.data$lo, ymax=.data$hi),
            colour=barcolor, width=ebwidth, show.legend=FALSE)
    }
    if (!is.null(pvdf)) { # box Error: Continuous value supplied to discrete scale
      pvlbl = ifelse(is.null(pvprefix)||pvlab=="p.signif",
                     pvlab, paste(pvprefix,"{",pvlab,"}",sep=""))
      #cat("\npvlbl,pvlab:",pvlbl,"'",pvlab,"'")
      if (length(pvypos)>1) pvstinc = 0
      for (ilin in 1:nrow(pvdf)) {
        pvdf[ilin,1] = barntoxm(pvdf[ilin,1]); 
        pvdf[ilin,2] = barntoxm(pvdf[ilin,2]);
        #pvdf[ilin,3] = scales::pvalue(pvdf[ilin,3])
      }
      #cat("\npvsi,pvtipl,pvdf,pvypos:",pvstinc,pvtipl,"\n"); print(pvdf); print(pvypos)
      if (is.null(pvsize)&&(pvlab!="p")) pvsize = 7
      p <- p + 
        stat_pvalue_manual(pvdf, y.position=pvypos, step.increase=pvstinc,
          size=pvsize, label = pvlbl, hide.ns=F, tip.length=pvtipl,
          bracket.shorten=0.01)
                    #??? label = "p = {scales::pvalue(pvdf[,3])}"
      #cat("\ndid stat_pvalue_manual")
    }
    #cu_plout(p); p
  }
  else { # "box" "violin" "rod"
    if (is.null(posd)) posd = 
        ifelse(plot=="box",0.75,ifelse(plot=="violin",0.9,0.9))
    p <- ggplot(df,aes(x=.data$group1,y=.data$depvar,color=.data$group2,fill=.data$group2))
    if (plot=="box") {p <- p + geom_boxplot(width=width); vjus = -1}
    else if (plot=="violin") {p <- p + geom_violin(trim=F); vjus = -5}
    else vjus = ifelse(dots>0,-1,1)  # "rod"
    p <- p + xlab(g1name)+ylab(depname) + labs(fill=g2name)
    if (!is.null(letbar)) { # why this fix? bug in geom text?
      letbat = c(letbar[1]); j = 1; nlevboth = nlev1*nlev2
      for (i in 2:nlevboth) {
        j = j+nlev2; if (j>nlevboth) j = j-nlevboth+1
        letbat[i] = letbar[j]
      }
      # unlike the bars, stat_summary drops a padded all-NA group outright,
      # so here letbat must shrink to the combinations that have data
      if (length(letbat) == length(ifpres2)) letbat = letbat[ifpres2]
      #print(letbar); print(letbat)
      p <- p + stat_summary(geom="text",label=letbat,
      fun=max,vjust=vjus,aes(group=.data$group2),hjust=0.25,position=position_dodge(posd))
    }
    if (plot!="box" && ebars>0) {
      funname = switch(ebars, ggpubr::mean_sd, ggplot2::mean_se,
                       ggplot2::mean_cl_boot, ggpubr::median_q1q3)
      legTF = ifelse(plot=="violin",TRUE,FALSE)
      p <- p + stat_summary(fun.data = funname, show.legend = legTF, 
                position=position_dodge(width=posd), geom = "pointrange")
    }
    #dotplot does only dots, so dotshape and dotcolor no use
    if (is.null(dotcolor)) dotcolor = ifelse(dots==1, "white", "grey")
    if (dots>0) if (dots==1) 
      p <- p + 
      ggplot2::geom_jitter(aes(x=.data$group1,y=.data$depvar,fill=.data$group2, shape=.data$group2),
                  color = "black", stroke=1.5,
                  position = position_jitterdodge(dodge.width=posd,
                                                  jitter.width=0.4,jitter.height=0)) +
      scale_shape_manual(values = dotshape)
    else if (barfill=="white")
      p <- p + ggplot2::geom_jitter(aes(shape=.data$group1,col=.data$group1), size=2,height=0,width=0.05)
    else p <- p + ggplot2::geom_jitter(color=dotcolor, size=2,height=0,width=0.05)
    # p <- p + scale_shape_manual(values=c(18,18,18))
  }
  # cu_plout(p); p
  if (linetype !="n") {
    funname = ifelse(ebars==4 || plot=="box","median","mean")
    if (!is.null(ebdf))  # explicit x, for the reason given where ebdf is built
      p <- p + ggplot2::geom_line(data=ebdf, inherit.aes=FALSE,
            aes(x=.data$xnum, y=.data$ctr, group=.data$group2, colour=.data$group2),
            linetype=linetype, linewidth=linesize, show.legend=FALSE) +
               ggplot2::geom_point(data=ebdf, inherit.aes=FALSE,
            aes(x=.data$xnum, y=.data$ctr, group=.data$group2), show.legend=FALSE)
    else p <- p + stat_summary(fun=funname, geom="line", aes(group=.data$group2,color=.data$group2),
          position=position_dodge(width=posd), linetype=linetype, linewidth=linesize) +
             stat_summary(fun=funname, geom="point", aes(group=.data$group2),
                position=position_dodge(width=posd))
  }
  pal=barfill
  if (pal == "colors") pal="lancet"
  if (is.null(theme)) theme = "bw"
  if (!(theme %in% c("grey","gray","bw","linedraw","light","dark","minimal","classic","void"))) {
    message("theme='",theme,"' no good. Taken to be 'bw'"); theme = "bw"
  }
  funtheme = get(paste("theme_",theme,sep=""))
  # cu_plout(p); p
  p <- p + funtheme() 
  # cu_plout(p); p
  # above must come before ggtitle, else jus is ineffective
  if (title!="") {
    if (is.null(titlejust)) jus = 0.5
    else if (is.numeric(titlejust)) jus = titlejust
    else if (titlejust=="left") jus = 0
    else if (titlejust=="right") jus = 1
    else jus = 0.5
    p <- p + ggtitle(title) + theme(plot.title = element_text(hjust=jus))
  }
  p <- p + 
    theme(axis.line = element_line(color=axiscolor,linewidth=axisthick),
          axis.ticks= element_line(color=tickcolor,linewidth=tickthick), # color ignored
          axis.ticks.length=unit(ticklength,"mm"),
          legend.title = element_text(size=legheadsize),
          legend.text = element_text(size=legtextsize))
  p <- ggpar(p, palette=pal, font.family=fontfamily,
             font.main = fontmain, font.x = fontxname, font.y = fontyname,
             font.xtickslab = fontxticks, font.ytickslab = fontyticks,
             xticks.by=xticks.by, yticks.by=yticks.by,
             x.text.angle=xangle, y.text.angle=yangle, 
             caption=caption, orientation=orientation, yscale=yscale) + 
       labs(fill = g2name) +  # colour = g2name, 
       geom_hline(yintercept=0)
  cu_plout(p,progname, suff=suff, ftype=ftype, fname=fname, scale=fscale,
           width=fwidth, height=fheight, dpi=dpi, remove=remove)
  p # print(p)
}
