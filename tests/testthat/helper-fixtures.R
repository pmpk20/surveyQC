# Synthetic fixtures shared by the tests and the internal release proof scripts.
# Every response, CSV and QSF here is constructed in R; no respondent data are used.

setup_fixture <- function() {
  s<-qc_simulate(seed=1)
  choices<-c("Strongly disagree","Disagree","Neither agree nor disagree","Agree","Strongly agree","Don't know")
  item<-function(text)list(Display=text)
  sq<-function(id,tag,type,text,...)list(Element="SQ",PrimaryAttribute=id,
    Payload=c(list(QuestionID=id,DataExportTag=tag,QuestionType=type,QuestionText=text),list(...)))
  elements<-lapply(seq_along(s$grids),function(i) {
    cols<-s$grids[[i]]
    rows<-lapply(seq_along(cols),function(j)item(paste0("Travel attitude ",j,if(cols[j] %in% s$reversed[[names(s$grids)[i]]])" (R)" else "")))
    names(rows)<-as.character(seq_along(cols))
    answers<-stats::setNames(lapply(choices,item),as.character(seq_along(choices)))
    sq(paste0("QID",i),names(s$grids)[i],"Matrix","How much do you agree?",Selector="Likert",SubSelector="SingleAnswer",
       ChoiceDataExportTags=FALSE,Choices=rows,Answers=answers,RecodeValues=as.list(stats::setNames(c(1:5,99),1:6)))
  })
  elements<-c(elements,lapply(seq_along(s$open_text),function(i)sq(paste0("QID",i+10),s$open_text[i],"TE","Please explain why you chose this journey",Selector=c("ESTB","ML","SL","SL")[i])),
    list(sq("QID90","frequency","Matrix","How often do you travel?",Selector="Likert",SubSelector="SingleAnswer",
      Choices=list(`1`=item("Bus"),`2`=item("Train"),`3`=item("Walk")),
      Answers=list(`1`=item("Never"),`2`=item("Sometimes"),`3`=item("Always"))),
      sq("QID91","email","TE","Your email address",Selector="SL"),
      sq("QID92","flights","TE","How many flights in 2022?",Selector="FORM"),
      sq("QID93","LOOP_COUNTER","TE","<script>var counter = 1; document.hidden = true;</script>",Selector="ML"),
      sq("QID94","other_text","TE","You selected Other, please specify",Selector="SL"),
      sq("QID95","VRN_List","TE","Vehicle registration numbers",Selector="ML"),
      sq("QID96","numeric_essay","TE","Please explain",Selector="ML"),
      sq("QID97","validated_number","TE","Please explain the number",Selector="ML",Validation=list(Settings=list(Type="ContentType",ContentType="ValidNumber"))),
      sq("QID98","hidden_text","TE","Please comment",Selector="ML",DataVisibility=list(Hidden=TRUE)),
      sq("QID99","likelihood","Matrix","How likely are you to take these actions?",Selector="Likert",SubSelector="SingleAnswer",ChoiceDataExportTags=FALSE,
        Choices=list(`1`=item("Buy a car"),`2`=item("Cycle"),`3`=item("Take the bus")),
        Answers=list(`1`=item("Very unlikely"),`2`=item("Unlikely"),`3`=item("Likely"),`4`=item("Very likely"),`5`=item("Don't know"),`6`=item("Not applicable")))))
  for(i in 1:6)elements<-c(elements,list(sq(paste0("page",i),paste0("page",i),"DB",paste(rep("word",c(25,45,80,120,180,240)[i]),collapse=" "),Selector="TB")))
  question_ids<-vapply(elements,function(e)e$Payload$QuestionID,"")
  elements<-c(elements,list(list(Element="BL",Payload=list(list(ID="BL_1",Type="Default",
    BlockElements=lapply(question_ids,function(id)list(Type="Question",QuestionID=id))))),
    list(Element="FL",Payload=list(Type="Root",Flow=list(list(Type="Block",ID="BL_1"))))))
  # Backup exports can retain both trashed and inactive copies of a live tag.
  trash<-elements[[1]];trash$PrimaryAttribute<-trash$Payload$QuestionID<-"QID_TRASH"
  trash$Payload$Choices<-trash$Payload$Choices[1:2]
  inactive<-trash;inactive$PrimaryAttribute<-inactive$Payload$QuestionID<-"QID_UNUSED"
  bl<-which(vapply(elements,function(e)identical(e$Element,"BL"),FALSE))
  elements[[bl]]$Payload<-c(elements[[bl]]$Payload,list(
    list(ID="BL_TRASH",Type="Trash",BlockElements=list(list(Type="Question",QuestionID="QID_TRASH"))),
    list(ID="BL_UNUSED",Type="Default",BlockElements=list(list(Type="Question",QuestionID="QID_UNUSED")))))
  elements<-c(list(trash),elements,list(inactive))
  qsf<-structure(list(SurveyEntry=list(SurveyName="Synthetic QC fixture"),SurveyElements=elements),class="qsf_raw")
  d<-s$responses
  for(col in unlist(s$grids,use.names=FALSE))d[[col]]<-choices[d[[col]]]
  d$frequency_1<-d$frequency_2<-d$frequency_3<-"Sometimes";d$email<-"synthetic@example.invalid"
  d$flights_1<-"4";d$LOOP_COUNTER<-"1";d$other_text<-"a short other reply"
  d$VRN_List<-"FAKE-REG";d$numeric_essay<-as.character(seq_len(nrow(d)))
  d$validated_number<-"12";d$hidden_text<-"a comment never displayed"
  d$likelihood_1<-"Don't know";d$likelihood_2<-"Not applicable";d$likelihood_3<-"Likely"
  # Explicitly test both default and QSF-specific missing-answer codes.
  d$grid1_1[1]<-"-99";s$responses$grid1_1[1]<-NA_real_
  d$grid2_1[2]<-"99";s$responses$grid2_1[2]<-NA_real_
  d$PageLog<-vapply(d$respondent_id,function(id) {
    p<-s$page_times[s$page_times$respondent_id==id,]
    paste(paste(seq_len(nrow(p)),p$page,format(p$seconds,digits=17,trim=TRUE),0,"n",sep=":"),collapse="|")
  },"")
  names(d)[names(d)=="respondent_id"]<-"ResponseId"
  names(d)[names(d)=="duration_seconds"]<-"Duration (in seconds)"
  names(d)[names(d)=="start_time"]<-"StartDate"
  names(d)[names(d)=="ip_address"]<-"IPAddress"
  chars<-as.data.frame(lapply(d,as.character),check.names=FALSE)
  descriptions<-chars[1,,drop=FALSE];descriptions[]<-lapply(names(chars),identity)
  imports<-descriptions;imports[]<-lapply(names(chars),function(nm)paste0('{"ImportId":"',nm,'"}'))
  path<-tempfile(fileext=".csv");utils::write.csv(rbind(descriptions,imports,chars),path,row.names=FALSE)
  list(sim=s,export=path,qsf=qsf)
}

comparison_fixture <- function() {
  set.seed(9);n<-60
  d<-data.frame(respondent_id=paste0("synthetic-",1:n),source=rep(c("a","b","c"),each=20),
    device_key=paste0("device-",1:n),start_time=as.POSIXct("2026-01-01",tz="UTC")+1:n*60,
    duration_seconds=rep(7200,n),stringsAsFactors=FALSE)
  cols<-paste0("g_",1:24);for(col in cols)d[[col]]<-sample(1:5,n,TRUE)
  d[2,cols]<-d[1,cols];d$device_key[2]<-d$device_key[1]
  list(data=d,grids=list(g=cols))
}
