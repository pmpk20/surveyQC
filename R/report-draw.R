qc_report_wrap <- function(text, width, size=9) {
  words<-strsplit(text,"[[:space:]]+")[[1]]
  lines<-character();line<-""
  for(word in words) {
    candidate<-if(nzchar(line))paste(line,word) else word
    if(graphics::strwidth(candidate,units="inches",cex=size/12)>width) {
      if(!nzchar(line))stop("A report label cannot fit at the minimum readable font size.",call.=FALSE)
      lines<-c(lines,line);line<-word
    } else line<-candidate
  }
  c(lines,line)
}

qc_report_canvas <- function(file,width=11.69,height=8.27) {
  grDevices::pdf(file,width=width,height=height,pointsize=12,family="Helvetica",useDingbats=FALSE,
                 title="Survey quality report",author="surveyQC",compress=FALSE)
  device<-grDevices::dev.cur()
  graphics::par(mar=rep(0,4),xaxs="i",yaxs="i",family="Helvetica")
  graphics::plot.new()
  graphics::plot.window(xlim=c(0,width),ylim=c(0,height),xaxs="i",yaxs="i")
  device
}

qc_report_draw_audit <- function(state,file) {
  device<-qc_report_canvas(file)
  on.exit(grDevices::dev.off(device),add=TRUE)
  ink<-"#152B3C";muted<-"#526575";left<-.42;right<-11.27
  text<-function(x,y,label,size=9,col=ink,adj=c(0,1),font=1)
    graphics::text(x,y,label,cex=size/12,col=col,adj=adj,font=font)
  flow<-state$flow;counts<-state$audit_counts;ns<-nrow(flow)
  rows<-unique(counts[c("decision","combination")])
  label_width<-4.1;cw<-(right-left-label_width)/(ns+1)
  if(cw<graphics::strwidth(as.character(nrow(state$flags)),units="inches",cex=.75)+.14)
    stop("Too many sources for a readable one-page audit.",call.=FALSE)
  if(nrow(rows)>15)stop("Unexpected evidence-family combinations.",call.=FALSE)
  text(left,7.9,"SURVEY QUALITY AUDIT",20,font=2)
  text(left,7.48,paste0(nrow(state$flags)," input rows | ",ns," sources | ",toupper(state$weighting$status),
    " | review policy: ",state$review_action),10,col=muted)
  totals<-table(factor(state$flags$decision,levels=c("keep","review","remove")))
  text(left,7.12,paste0("KEEP ",totals[1],"     REVIEW ",totals[2],"     REMOVE ",totals[3],
    "     RETAINED ",nrow(state$cleaned)),12,col="#126782",font=2)
  top<-6.75;centres<-left+label_width+(seq_len(ns+1)-.5)*cw
  graphics::rect(left,top-.27,right,top,col=ink,border=NA)
  text(left+.06,top-.06,"Decision and contributing evidence families",col="white",font=2)
  for(j in seq_len(ns+1))text(centres[j],top-.06,c(flow$panel,"Total")[j],col="white",adj=c(.5,1),font=2)
  y<-top-.29
  if(!nrow(rows))text(left+.06,y,"No review or removal records.")
  for(i in seq_len(nrow(rows))) {
    if(i%%2)graphics::rect(left,y-.20,right,y,col="#F0F5F8",border=NA)
    text(left+.06,y-.025,paste0(if(rows$decision[i]=="remove")"Remove: " else "Review: ",rows$combination[i]))
    at<-counts$decision==rows$decision[i] & counts$combination==rows$combination[i]
    v<-vapply(flow$source,function(src)sum(counts$n[at & counts$source==src]),0)
    for(j in seq_len(ns+1))text(centres[j],y-.025,as.character(c(v,sum(v))[j]),adj=c(.5,1))
    y<-y-.20
  }
  top<-y-.20
  text(left,top,"RAW FLAGS - overlapping; a respondent can appear in several rows",10,font=2)
  flags<-grep("^flag_",names(state$flags),value=TRUE)
  half<-ceiling(length(flags)/2);row_height<-.14
  if(top-.48-half*row_height<.48)stop("Flag table cannot fit on one page at 9 pt.",call.=FALSE)
  for(i in seq_along(flags)) {
    block<-(i-1)%/%half;row<-(i-1)%%half;x<-left+block*5.5
    if(row==0) {
      text(x,top-.25,"Diagnostic flag",font=2)
      text(x+4.35,top-.25,"Remove",adj=c(1,1),font=2)
      text(x+5.15,top-.25,"Review",adj=c(1,1),font=2)
    }
    yy<-top-.48-row*row_height
    text(x,yy,sub("^flag_","",flags[i]))
    on<-qc_as_flag(state$flags[[flags[i]]])
    text(x+4.35,yy,as.character(sum(on & state$flags$decision=="remove")),adj=c(1,1))
    text(x+5.15,yy,as.character(sum(on & state$flags$decision=="review")),adj=c(1,1))
  }
  text(left,.38,"Family counts reconcile to the private ledger; weak-only signals follow the decision rule. Source aliases use the local key.",col=muted)
  invisible(list(pages=1L,font_points=9L,table_rows=nrow(rows),public_source_aliases=flow$panel))
}

qc_report_draw_flow <- function(state,file) {
  flow<-state$flow;width<-11.69;height<-max(8.27,5.7+.24*(nrow(flow)+1))
  device<-qc_report_canvas(file,width,height)
  on.exit(grDevices::dev.off(device),add=TRUE)
  ink<-"#152B3C";muted<-"#526575";blue<-"#126782"
  text<-function(x,y,label,size=10,col=ink,adj=c(.5,.5),font=1)
    graphics::text(x,y,label,cex=size/12,col=col,adj=adj,font=font)
  box<-function(x,y,label,fill="#F0F5F8") {
    graphics::rect(x-1.48,y-.30,x+1.48,y+.30,col=fill,border="#C8D7E0")
    text(x,y,label,10,font=2)
  }
  totals<-vapply(c("keep","review","remove"),function(x)sum(state$flags$decision==x),0L)
  text(.42,height-.38,"PARTICIPANT DISPOSITION",20,adj=c(0,1),font=2)
  text(.42,height-.85,"CONSORT-style presentation of QC decisions; not a trial-compliance claim.",9,col=muted,adj=c(0,1))
  input_y<-height-1.55;branch_y<-height-2.65;final_y<-height-3.75
  box(width/2,input_y,paste0("Input response rows: ",nrow(state$flags)))
  x<-c(1.95,width/2,width-1.95)
  for(i in 1:3)graphics::arrows(width/2,input_y-.30,x[i],branch_y+.30,length=.08,col=blue)
  box(x[1],branch_y,paste0("Remove: ",totals["remove"]))
  box(x[2],branch_y,paste0("Review: ",totals["review"]))
  box(x[3],branch_y,paste0("Keep: ",totals["keep"]))
  box(x[1],final_y,paste0("Excluded: ",sum(!state$retain)))
  box(x[3],final_y,paste0("Retained: ",sum(state$retain)),fill="#E1F0F0")
  graphics::arrows(x[1],branch_y-.30,x[1],final_y+.30,length=.08,col=blue)
  graphics::arrows(x[3],branch_y-.30,x[3],final_y+.30,length=.08,col=blue)
  target<-if(state$review_action=="retain")x[3] else x[1]
  graphics::arrows(x[2],branch_y-.30,target,final_y+.30,length=.08,col=blue)
  text(x[2],final_y,paste0("Reviews ",if(state$review_action=="retain")"retained, unresolved" else "excluded by policy"),9,col=muted)
  top<-height-4.42
  headers<-c("Panel","Input","Keep","Review","Remove","Retained")
  numeric_names<-c("input","keep","review","remove","retained")
  positions<-seq(.8,width-.8,length.out=6)
  graphics::rect(.42,top-.27,width-.42,top,col=ink,border=NA)
  for(j in seq_along(headers))text(positions[j],top-.135,headers[j],9,col="white",font=2)
  table<-rbind(data.frame(panel=flow$panel,flow[numeric_names]),
               data.frame(panel="Total",as.list(colSums(flow[numeric_names]))))
  for(i in seq_len(nrow(table))) {
    y<-top-.27-(i-.5)*.24
    if(i%%2)graphics::rect(.42,y-.12,width-.42,y+.12,col="#F0F5F8",border=NA)
    for(j in seq_along(headers))text(positions[j],y,as.character(table[[j]][i]),9,font=if(i==nrow(table))2 else 1)
  }
  bottom<-top-.27-nrow(table)*.24-.30
  text(.42,bottom,paste0(toupper(state$weighting$status),". Every input row has one decision; raw flag counts overlap."),9,adj=c(0,1),col=muted)
  text(.42,bottom-.18,"Eligibility/completion were not independently assessed. Source aliases are decoded in the local source key.",9,adj=c(0,1),col=muted)
  invisible(list(pages=1L,font_points=9L))
}
