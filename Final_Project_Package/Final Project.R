# STAT 40001 / STAT 50001 - Final Project
# Nick Steltzner, Monish Gasikanti, Motasem Amereh
# Work Arrangement and Annual Compensation Among Software Developers
# Dataset: 2024 baseline and 2023-2026 Stack Overflow Developer Surveys

alpha=0.05
options(contrasts=c("contr.treatment","contr.poly"))
# Work arrangement: In-person reference; survey year: 2023 reference.

# Data Cleaning -----------------------------------------------------------

Survey=read.csv("data/stackoverflow_survey_single_response.csv")
Crosswalk=read.csv("data/qname_levels_single_response_crosswalk.csv")

dim(Survey)

RemoteKey=subset(Crosswalk,qname=="remote_work",select=c(level,label))
names(RemoteKey)=c("remote_work","work_arrangement")
RemoteKey$remote_work=as.numeric(RemoteKey$remote_work)

MainKey=subset(Crosswalk,qname=="main_branch",select=c(level,label))
names(MainKey)=c("main_branch","main_branch_label")
MainKey$main_branch=as.numeric(MainKey$main_branch)

stopifnot(!anyDuplicated(RemoteKey$remote_work),
          !anyDuplicated(MainKey$main_branch))

AnalysisRaw=merge(Survey,RemoteKey,by="remote_work",all.x=T)
AnalysisRaw=merge(AnalysisRaw,MainKey,by="main_branch",all.x=T)

AnalysisRaw=subset(AnalysisRaw,
                   main_branch_label=="I am a developer by profession" &
                     work_arrangement %in% c("Remote","Hybrid (some remote, some in-person)","In-person") &
                     is.finite(converted_comp_yearly) & converted_comp_yearly>0)

AnalysisRaw=AnalysisRaw[,c("response_id","work_arrangement",
                           "converted_comp_yearly","years_code_pro","country")]
names(AnalysisRaw)=c("response_id","work_arrangement","salary_usd","years_code_pro","country")
stopifnot(!anyDuplicated(AnalysisRaw$response_id))

AnalysisRaw$work_arrangement=factor(AnalysisRaw$work_arrangement,
                                    levels=c("In-person","Hybrid (some remote, some in-person)","Remote"),
                                    labels=c("In-person","Hybrid","Remote"))

# Same IQR rule as the midterm, calculated on the worldwide data.
Q1Salary=quantile(AnalysisRaw$salary_usd,0.25)
Q3Salary=quantile(AnalysisRaw$salary_usd,0.75)
SalaryIQR=IQR(AnalysisRaw$salary_usd)
Lower=max(0,Q1Salary-1.5*SalaryIQR)
Upper=Q3Salary+1.5*SalaryIQR

Analysis=subset(AnalysisRaw,salary_usd>=Lower & salary_usd<=Upper)

cat("There were",nrow(Survey),"survey responses and",nrow(AnalysisRaw),
    "eligible developers before the IQR rule. After cleaning there are",
    nrow(Analysis),"developers. The upper cutoff is $",round(Upper,2),".\n")

if(nrow(Survey)!=65437 | nrow(AnalysisRaw)!=21541 | nrow(Analysis)!=20631){
  warning("Counts differ from the midterm. Check the source files before presenting.")
}

# Salary is in thousands of dollars for easier model interpretation.
AnalysisRaw$salary_k=AnalysisRaw$salary_usd/1000
Analysis$salary_k=Analysis$salary_usd/1000

# Keep the same valid experience range used in the midterm.
# Center at 10 years to make work-arrangement coefficients easy to interpret.
Experience=subset(Analysis,is.finite(years_code_pro) &
                    years_code_pro>=0 & years_code_pro<=60)
Experience$Experience10=Experience$years_code_pro-10

US=subset(Experience,country=="United States of America")

USRaw=subset(AnalysisRaw,country=="United States of America" &
               is.finite(years_code_pro) & years_code_pro>=0 & years_code_pro<=60)
USRaw$Experience10=USRaw$years_code_pro-10

cat("Worldwide experience sample:",nrow(Experience),
    "\nUS experience sample (trimmed):",nrow(US),
    "\nUS experience sample (untrimmed):",nrow(USRaw),"\n")

dir.create("Final_Results",showWarnings=FALSE)
Colors=c("lightblue","lightgreen","lightyellow")
LineColors=c("steelblue4","darkgreen","darkorange3")
Groups=levels(Analysis$work_arrangement)

# Q1 - Midterm results and descriptive statistics -------------------------

SalarySummary=data.frame(
  Group=Groups,
  N=as.vector(table(Analysis$work_arrangement)),
  Mean=as.vector(tapply(Analysis$salary_usd,Analysis$work_arrangement,mean)),
  Median=as.vector(tapply(Analysis$salary_usd,Analysis$work_arrangement,median)),
  SD=as.vector(tapply(Analysis$salary_usd,Analysis$work_arrangement,sd)))
SalarySummary

ExperienceSummary=aggregate(years_code_pro~work_arrangement,
                            data=Experience,mean)
USSummary=aggregate(cbind(salary_usd,years_code_pro)~work_arrangement,
                    data=US,mean)

OverallMedian=median(Analysis$salary_usd)
Analysis$salary_group=ifelse(Analysis$salary_usd>=OverallMedian,
                             "At or above median","Below median")
SalaryTable=table(Analysis$work_arrangement,Analysis$salary_group)
SalaryPercent=round(prop.table(SalaryTable,margin=1)*100,1)
SalaryPercent

Q1=chisq.test(SalaryTable)
Q1
Remote=subset(Analysis,work_arrangement=="Remote")
InPerson=subset(Analysis,work_arrangement=="In-person")
Q2=t.test(Remote$salary_usd,InPerson$salary_usd)
Q2
ExperienceCor=cor(Experience$years_code_pro,Experience$salary_usd)
ExperienceCor

png("Final_Results/01_SalaryBoxplot.png",width=1500,height=900,res=150)
par(mar=c(5,5,3,1))
boxplot(salary_k~work_arrangement,data=Analysis,col=Colors,
        main="Annual Compensation by Work Arrangement",xlab="Work Arrangement",
        ylab="Annual compensation (USD, thousands)",las=1)
dev.off()

# Q2 - Do all three mean salaries differ? ---------------------------------

cat("H0: All three work arrangements have the same mean compensation.
    Ha: At least one mean compensation is different.\n")

ANOVAmodel=aov(salary_k~work_arrangement,data=Analysis)
ANOVAtable=summary(ANOVAmodel)[[1]]
ANOVAtable

Tukey=TukeyHSD(ANOVAmodel)
Tukey

# The groups have different spreads and sizes, so check with Welch ANOVA.
# The rank test is an additional check for skew, not a test of mean equality.
VarianceTest=fligner.test(salary_k~work_arrangement,data=Analysis)
Welch=oneway.test(salary_k~work_arrangement,data=Analysis,var.equal=FALSE)
Welch
RankTest=kruskal.test(salary_k~work_arrangement,data=Analysis)

# Welch comparisons with Holm adjustment are the main pairwise results.
Pairwise=pairwise.t.test(Analysis$salary_k,Analysis$work_arrangement,
                         pool.sd=FALSE,p.adjust.method="holm")
Pairwise

if(Welch$p.value<alpha){
  cat("We reject H0 using Welch ANOVA. At least one mean salary differs.\n")
}else{
  cat("We fail to reject H0 using Welch ANOVA.\n")
}

# Q3 - Does experience change the findings? -------------------------------

# Compare models using the SAME rows to avoid confusing sample changes
# with the effect of adding experience.
GlobalRaw=lm(salary_k~work_arrangement,data=Experience)
GlobalExperience=lm(salary_k~Experience10,data=Experience)
GlobalAdjusted=lm(salary_k~work_arrangement+Experience10,data=Experience)
GlobalInteraction=lm(salary_k~work_arrangement*Experience10,data=Experience)

GlobalGradeTest=anova(GlobalRaw,GlobalAdjusted)
GlobalWorkTest=anova(GlobalExperience,GlobalAdjusted)
GlobalInteractionTest=anova(GlobalAdjusted,GlobalInteraction)

if(GlobalInteractionTest[2,"Pr(>F)"]<alpha){
  GlobalFinal=GlobalInteraction
  cat("The worldwide slopes differ. Use the interaction model.\n")
}else{
  GlobalFinal=GlobalAdjusted
  cat("There is not enough evidence of different worldwide slopes.
      Use the additive model.\n")
}
summary(GlobalFinal)
# Joint test of work arrangement, including interaction if retained.
GlobalFinalTest=anova(GlobalExperience,GlobalFinal)

# Range of experience within each group, to avoid extrapolating.
aggregate(years_code_pro~work_arrangement,data=Experience,range)
aggregate(years_code_pro~work_arrangement,data=US,range)
stopifnot(all(tapply(Experience$years_code_pro,Experience$work_arrangement,min)<=10),
          all(tapply(Experience$years_code_pro,Experience$work_arrangement,max)>=10),
          all(tapply(US$years_code_pro,US$work_arrangement,min)<=10),
          all(tapply(US$years_code_pro,US$work_arrangement,max)>=10))

# Q4 - Compare developers within one country ------------------------------

# In-person is the reference group. Experience10=0 means 10 years.
USUnadjusted=lm(salary_k~work_arrangement,data=US)
USExperience=lm(salary_k~Experience10,data=US)
USAdjusted=lm(salary_k~work_arrangement+Experience10,data=US)
USInteraction=lm(salary_k~work_arrangement*Experience10,data=US)

USGradeTest=anova(USUnadjusted,USAdjusted)
USWorkTest=anova(USExperience,USAdjusted)
USInteractionTest=anova(USAdjusted,USInteraction)

if(USInteractionTest[2,"Pr(>F)"]<alpha){
  USFinal=USInteraction
  cat("The US interaction is significant. The salary gap can vary with experience.\n")
}else{
  USFinal=USAdjusted
  cat("The US interaction is not significant. Keep the additive ANCOVA model.\n")
}

summary(USFinal)
confint(USFinal)
USFinalTest=anova(USExperience,USFinal)

# Since experience is centered, these coefficients compare each group with
# in-person developers at 10 years. Raw models compare unadjusted means.
Contrast=function(Model){
  Terms=c("work_arrangementHybrid","work_arrangementRemote")
  data.frame(Group=c("Hybrid","Remote"),
             Difference=unname(coef(Model)[Terms])*1000,
             Lower=confint(Model)[Terms,1]*1000,
             Upper=confint(Model)[Terms,2]*1000,
             row.names=NULL)
}

GlobalUnadjustedResults=Contrast(GlobalRaw)
GlobalResults=Contrast(GlobalFinal)
USUnadjustedResults=Contrast(USUnadjusted)
USResults=Contrast(USFinal)

Comparison=rbind(
  data.frame(Model="Worldwide: unadjusted",GlobalUnadjustedResults),
  data.frame(Model="Worldwide: adjusted at 10 years",GlobalResults),
  data.frame(Model="US: unadjusted",USUnadjustedResults),
  data.frame(Model="US: adjusted at 10 years",USResults))
Comparison

# Draw fitted lines only over experience ranges shared by all US groups.
CommonMin=max(tapply(US$years_code_pro,US$work_arrangement,min))
CommonMax=min(tapply(US$years_code_pro,US$work_arrangement,max))
x=seq(CommonMin,CommonMax,length.out=100)

png("Final_Results/05_USExperience.png",width=1500,height=900,res=150)
par(mar=c(5,5,4,2))
plot(US$years_code_pro,US$salary_k,
     col=adjustcolor(LineColors[as.numeric(US$work_arrangement)],alpha.f=0.13),
     pch=16,cex=0.5,main="US Developers: Experience and Compensation",
     xlab="Years of professional coding experience",
     ylab="Annual compensation (USD, thousands)",las=1)
for(i in 1:3){
  NewData=data.frame(work_arrangement=factor(Groups[i],levels=Groups),
                     Experience10=x-10)
  lines(x,predict(USFinal,NewData),col=LineColors[i],lwd=3)
}
legend("top",legend=Groups,col=LineColors,lwd=3,horiz=TRUE,bty="n")
dev.off()

png("Final_Results/06_AdjustedDifferences.png",width=1500,height=950,res=150)
par(mar=c(5,15,4,2))
Labels=paste(sub("Worldwide", "World", Comparison$Model),
             Comparison$Group,sep=" | ")
y=rev(seq_len(nrow(Comparison)))
plot(Comparison$Difference/1000,y,xlim=range(c(0,Comparison$Lower,Comparison$Upper))/1000,
     ylim=c(0.5,nrow(Comparison)+0.5),yaxt="n",pch=19,
     col=rep(c("darkgreen","darkorange3"),4),
     main="Salary Differences Relative to In-person",
     xlab="Difference in compensation (USD, thousands)",ylab="")
axis(2,at=y,labels=Labels,las=1,cex.axis=0.75)
segments(Comparison$Lower/1000,y,Comparison$Upper/1000,y,
         col=rep(c("darkgreen","darkorange3"),4),lwd=2)
abline(v=0,lty=2)
dev.off()

# Q5 - Model quality and sensitivity --------------------------------------

# Diagnostics from Homework 3: residuals, Q-Q plot, scale-location, leverage.
png("Final_Results/07_USDiagnostics.png",width=1500,height=1100,res=150)
par(mfrow=c(2,2),mar=c(4,4,3,1))
plot(USFinal)
dev.off()

USFullModel=lm(formula(USFinal),data=USRaw)
summary(USFullModel)
USFullResults=Contrast(USFullModel)
USFullResults

# Log response is a sensitivity check for the right-skewed salary data.
# Use positive US salaries without IQR removal. Ratios are geometric means,
# not arithmetic salary differences; R-squared is not comparable across scales.
USRaw$LogSalary=log(USRaw$salary_usd)
USLogModel=lm(update(formula(USFinal),LogSalary~.),data=USRaw)
summary(USLogModel)
LogTerms=c("work_arrangementHybrid","work_arrangementRemote")
LogRatios=data.frame(Group=c("Hybrid","Remote"),
                     Ratio=exp(unname(coef(USLogModel)[LogTerms])),
                     Lower=exp(confint(USLogModel)[LogTerms,1]),
                     Upper=exp(confint(USLogModel)[LogTerms,2]),
                     row.names=NULL)
LogRatios

png("Final_Results/08_LogDiagnostics.png",width=1500,height=1100,res=150)
par(mfrow=c(2,2),mar=c(4,4,3,1))
plot(USLogModel)
dev.off()

# Q6 - What does the fitted US model predict? ------------------------------

NewDevelopers=data.frame(work_arrangement=factor(Groups,levels=Groups),
                         Experience10=0)

SalaryPrediction=predict(USFinal,NewDevelopers,interval="confidence",level=0.95)
IndividualPrediction=predict(USFinal,NewDevelopers,interval="prediction",level=0.95)

PredictionTable=data.frame(Group=Groups,
                           Mean=SalaryPrediction[,"fit"]*1000,
                           MeanLower=SalaryPrediction[,"lwr"]*1000,
                           MeanUpper=SalaryPrediction[,"upr"]*1000,
                           IndividualLower=IndividualPrediction[,"lwr"]*1000,
                           IndividualUpper=IndividualPrediction[,"upr"]*1000)
PredictionTable

# Narrow lines: prediction intervals; thick lines: confidence intervals for means.
png("Final_Results/09_USPredictions.png",width=1500,height=900,res=150)
par(mar=c(5,7,4,2))
plot(PredictionTable$Mean/1000,3:1,yaxt="n",pch=19,col=LineColors,
     xlim=range(c(0,PredictionTable$IndividualLower,PredictionTable$IndividualUpper))/1000,
     xlab="Annual compensation (USD, thousands)",ylab="",
     main="US Compensation at 10 Years of Coding Experience (2024)")
axis(2,at=3:1,labels=Groups,las=1)
segments(PredictionTable$IndividualLower/1000,3:1,PredictionTable$IndividualUpper/1000,3:1,col=LineColors,lwd=1)
segments(PredictionTable$MeanLower/1000,3:1,PredictionTable$MeanUpper/1000,3:1,col=LineColors,lwd=5)
points(PredictionTable$Mean/1000,3:1,pch=19,col=LineColors)
legend("bottomright",legend=c("95% mean CI","95% individual PI"),lwd=c(5,1),bty="n")
dev.off()

ModelQuality=data.frame(
  Model=c("Worldwide unadjusted","Worldwide final","US unadjusted","US final","US untrimmed","US log untrimmed"),
  N=c(nobs(GlobalRaw),nobs(GlobalFinal),nobs(USUnadjusted),nobs(USFinal),
      nobs(USFullModel),nobs(USLogModel)),
  R2=c(summary(GlobalRaw)$r.squared,summary(GlobalFinal)$r.squared,
       summary(USUnadjusted)$r.squared,summary(USFinal)$r.squared,
       summary(USFullModel)$r.squared,summary(USLogModel)$r.squared))
ModelQuality

Tests=data.frame(
  Test=c("Classical ANOVA","Welch ANOVA","Fligner equal variance","Kruskal-Wallis",
         "Worldwide experience added","Worldwide work arrangement adjusted",
         "Worldwide interaction","US experience added","US work arrangement adjusted","US interaction"),
  P=c(ANOVAtable[1,"Pr(>F)"],Welch$p.value,VarianceTest$p.value,RankTest$p.value,
      GlobalGradeTest[2,"Pr(>F)"],GlobalFinalTest[2,"Pr(>F)"],
      GlobalInteractionTest[2,"Pr(>F)"],USGradeTest[2,"Pr(>F)"],
      USFinalTest[2,"Pr(>F)"],USInteractionTest[2,"Pr(>F)"]))
Tests

# Q7 - Prepare the four annual surveys
Years=2023:2026
TrendFolder="Final_Results/Trends"
dir.create(TrendFolder,showWarnings=FALSE,recursive=TRUE)

# Each survey is imported separately. Only keep the fields we need.
Survey2023=read.csv("data/StackOverflow2023.csv")
dim(Survey2023)
stopifnot(all(c("RemoteWork","MainBranch","ConvertedCompYearly","WorkExp","Country") %in% names(Survey2023)))
# 2023 - professional developers, positive pay and comparable arrangements
Analysis2023=data.frame(survey_year=2023,
                        work_arrangement=trimws(Survey2023$RemoteWork),
                        salary_usd=suppressWarnings(as.numeric(trimws(Survey2023$ConvertedCompYearly))),
                        work_exp=suppressWarnings(as.numeric(trimws(Survey2023$WorkExp))),
                        country=trimws(Survey2023$Country),role=trimws(Survey2023$MainBranch))
Analysis2023=subset(Analysis2023,role=="I am a developer by profession" &
                      is.finite(salary_usd) & salary_usd>0 &
                      (work_arrangement %in% c("In-person","Remote") |
                         grepl("^Hybrid",work_arrangement,ignore.case=TRUE)))
Analysis2023$role=NULL

Survey2024=read.csv("data/StackOverflow2024.csv")
dim(Survey2024)
stopifnot(all(c("RemoteWork","MainBranch","ConvertedCompYearly","WorkExp","Country") %in% names(Survey2024)))
# 2024 - professional developers, positive pay and comparable arrangements
Analysis2024=data.frame(survey_year=2024,
                        work_arrangement=trimws(Survey2024$RemoteWork),
                        salary_usd=suppressWarnings(as.numeric(trimws(Survey2024$ConvertedCompYearly))),
                        work_exp=suppressWarnings(as.numeric(trimws(Survey2024$WorkExp))),
                        country=trimws(Survey2024$Country),role=trimws(Survey2024$MainBranch))
Analysis2024=subset(Analysis2024,role=="I am a developer by profession" &
                      is.finite(salary_usd) & salary_usd>0 &
                      (work_arrangement %in% c("In-person","Remote") |
                         grepl("^Hybrid",work_arrangement,ignore.case=TRUE)))
Analysis2024$role=NULL

Survey2025=read.csv("data/StackOverflow2025.csv")
dim(Survey2025)
stopifnot(all(c("RemoteWork","MainBranch","ConvertedCompYearly","WorkExp","Country") %in% names(Survey2025)))
# 2025 - professional developers, positive pay and comparable arrangements
Analysis2025=data.frame(survey_year=2025,
                        work_arrangement=trimws(Survey2025$RemoteWork),
                        salary_usd=suppressWarnings(as.numeric(trimws(Survey2025$ConvertedCompYearly))),
                        work_exp=suppressWarnings(as.numeric(trimws(Survey2025$WorkExp))),
                        country=trimws(Survey2025$Country),role=trimws(Survey2025$MainBranch))
Analysis2025=subset(Analysis2025,role=="I am a developer by profession" &
                      is.finite(salary_usd) & salary_usd>0 &
                      (work_arrangement %in% c("In-person","Remote") |
                         grepl("^Hybrid",work_arrangement,ignore.case=TRUE)))
Analysis2025$role=NULL

Survey2026=read.csv("data/StackOverflow2026.csv")
dim(Survey2026)
stopifnot(all(c("WorkSetting","CodeMain","ConvertedCompYearly","WorkExp","Country") %in% names(Survey2026)))
# 2026 - professional developers, positive pay and comparable arrangements
Analysis2026=data.frame(survey_year=2026,
                        work_arrangement=trimws(Survey2026$WorkSetting),
                        salary_usd=suppressWarnings(as.numeric(trimws(Survey2026$ConvertedCompYearly))),
                        work_exp=suppressWarnings(as.numeric(trimws(Survey2026$WorkExp))),
                        country=trimws(Survey2026$Country),role=trimws(Survey2026$CodeMain))
Analysis2026=subset(Analysis2026,role=="I create code as a primary part of my job" &
                      is.finite(salary_usd) & salary_usd>0 &
                      (work_arrangement %in% c("In-person","Remote") |
                         grepl("^Hybrid",work_arrangement,ignore.case=TRUE)))
Analysis2026$role=NULL

# Combine the four cleaned samples. Flexible / Your choice is excluded.
TrendRaw=rbind(Analysis2023,Analysis2024,Analysis2025,Analysis2026)
TrendRaw$work_arrangement[grepl("^Hybrid",TrendRaw$work_arrangement,
                                ignore.case=TRUE)]="Hybrid"
TrendRaw$country[TrendRaw$country %in% c("","NA","Prefer not to say")]=NA
TrendRaw$country[TrendRaw$country %in% c("United States","USA","US")]=
  "United States of America"
TrendRaw$country[TrendRaw$country %in% c("United Kingdom","UK")]=
  "United Kingdom of Great Britain and Northern Ireland"
TrendRaw$work_arrangement=factor(TrendRaw$work_arrangement,levels=Groups)
TrendRaw$survey_year=factor(TrendRaw$survey_year,levels=Years)
TrendRaw$salary_k=TrendRaw$salary_usd/1000
TrendRaw$YearNumber=as.numeric(as.character(TrendRaw$survey_year))-2023
TrendRaw$Experience10=TrendRaw$work_exp-10

# Sample checks before applying the same IQR rule to each year.
Before=table(TrendRaw$survey_year)
Before
if(!all(Before==c(44289,21541,15713,9434))) warning("Eligible counts differ from the previous run.")
# Apply the original IQR method separately within each survey year.
# Keep the untrimmed positive-salary sample for a sensitivity analysis.
TrendRaw$KeepIQR=FALSE
Cutoffs=data.frame()
for(Y in Years){
  Rows=TrendRaw$survey_year==Y
  Values=TrendRaw$salary_usd[Rows]
  Q1=quantile(Values,0.25); Q3=quantile(Values,0.75)
  LowerY=max(0,Q1-1.5*IQR(Values)); UpperY=Q3+1.5*IQR(Values)
  TrendRaw$KeepIQR[Rows]=Values>=LowerY & Values<=UpperY
  Cutoffs=rbind(Cutoffs,data.frame(Year=Y,Lower=LowerY,Upper=UpperY,
                                   Before=sum(Rows),After=sum(TrendRaw$KeepIQR[Rows])))
}
Trend=subset(TrendRaw,KeepIQR)
Cutoffs
cat("Total cleaned responses:",nrow(Trend),"\n")
if(nrow(Trend)!=87064) warning("Cleaned count differs from the previous run.")

# Q8 - Compensation and work arrangement over time ------------------------
TrendCounts=with(Trend,table(survey_year,work_arrangement))
TrendCounts
stopifnot(all(TrendCounts>1))
TrendShares=round(prop.table(TrendCounts,margin=1)*100,2)
TrendMeans=with(Trend,tapply(salary_usd,list(survey_year,work_arrangement),mean))
TrendMedians=with(Trend,tapply(salary_usd,list(survey_year,work_arrangement),median))
TrendMedians

png(file.path(TrendFolder,"01_MedianTrends.png"),width=1500,height=900,res=150)
par(mar=c(5,5,4,2))
matplot(Years,TrendMedians/1000,type="b",pch=19,lty=1,lwd=2,
        col=LineColors,xaxt="n",main="Median Compensation by Survey Year",
        xlab="Survey year",ylab="Annual compensation (nominal USD, thousands)",las=1)
axis(1,at=Years); legend("top",legend=Groups,col=LineColors,lty=1,pch=19,
                         horiz=TRUE,bty="n",cex=0.85)
dev.off()

png(file.path(TrendFolder,"02_WorkArrangementShares.png"),width=1500,height=900,res=150)
par(mar=c(5,5,4,2))
barplot(t(TrendShares),col=LineColors,ylim=c(0,110),
        main="Work Arrangement by Survey Year",ylab="Percent of cleaned sample")
legend("top",legend=Groups,fill=LineColors,horiz=TRUE,bty="n")
dev.off()

# Q9 - Has the compensation difference changed across years? -------------
# H0: Work arrangement gaps are the same across survey years.
# Ha: At least one gap varies across survey years.
# Factor year allows changes that are not necessarily linear.
YearAdd=lm(salary_k~work_arrangement+survey_year,data=Trend)
YearInteraction=lm(salary_k~work_arrangement*survey_year,data=Trend)
YearTest=anova(YearAdd,YearInteraction)
summary(YearInteraction)
if(YearTest[2,"Pr(>F)"]<alpha){
  cat("The unadjusted salary gaps differ across survey years.\n")
}else{
  cat("There is not enough evidence that the unadjusted salary gaps changed across years.\n")
}

# Q10 - Adjust for country and professional work experience ----------------
# All nested models use exactly the same rows.
TrendComplete=subset(Trend,is.finite(work_exp) & work_exp>=0 & work_exp<=60 &
                       !is.na(country) & country!="")
TrendComplete$country=factor(TrendComplete$country)
TrendComplete=droplevels(TrendComplete)
USYears=droplevels(subset(TrendComplete,country=="United States of America"))
cat("Complete worldwide sample:",nrow(TrendComplete),"\n")
if(nrow(TrendComplete)!=67952) warning("Complete-case count differs from the previous run.")
cat("Complete US sample:",nrow(USYears),"\n")
print(with(TrendComplete,table(survey_year,work_arrangement)))
print(with(USYears,table(survey_year,work_arrangement)))
stopifnot(nlevels(USYears$survey_year)==length(Years),
          nlevels(USYears$work_arrangement)==length(Groups),
          all(with(USYears,table(survey_year,work_arrangement))>1),
          all(with(TrendComplete,table(survey_year,work_arrangement))>1))

Model1=lm(salary_k~work_arrangement+survey_year,data=TrendComplete)
Model2=lm(salary_k~work_arrangement+survey_year+Experience10,data=TrendComplete)
Model3=lm(salary_k~work_arrangement+survey_year+Experience10+country,data=TrendComplete)
Model4=lm(salary_k~work_arrangement*survey_year+Experience10+country,data=TrendComplete)
ModelCompare=anova(Model1,Model2,Model3,Model4)
ModelCompare
AdjustedYearTest=anova(Model3,Model4)

# Linear year model: differences in the yearly rate of change, $1000/year.
LinearTrend=lm(salary_k~work_arrangement*YearNumber+Experience10+country,
               data=TrendComplete)
LinearTrendTest=anova(update(LinearTrend,.~.-work_arrangement:YearNumber),LinearTrend)
coef(summary(LinearTrend))[grep("YearNumber",rownames(coef(summary(LinearTrend)))),,drop=FALSE]

# Within US, country is constant. Compare like experience levels.
USYearAdd=lm(salary_k~work_arrangement+survey_year+Experience10,data=USYears)
USYearInteraction=lm(salary_k~work_arrangement*survey_year+Experience10,data=USYears)
USYearTest=anova(USYearAdd,USYearInteraction)
summary(USYearInteraction)

# Test whether experience slopes differ by work arrangement as well.
USYearExperience=update(USYearInteraction,.~.+work_arrangement:Experience10)
USExperienceTest=anova(USYearInteraction,USYearExperience)
USYearFinal=if(USExperienceTest[2,"Pr(>F)"]<alpha) USYearExperience else USYearInteraction
stopifnot(!anyNA(coef(Model4)),!anyNA(coef(USYearFinal)))

# Compare the unadjusted and adjusted interaction using identical rows.
CompleteInteraction=lm(salary_k~work_arrangement*survey_year,data=TrendComplete)
CompleteYearTest=anova(Model1,CompleteInteraction)
CompleteYearTest

# Test year interaction while keeping the chosen experience terms.
USReduced=lm(update(formula(USYearFinal),.~.-work_arrangement:survey_year),data=USYears)
USFinalYearTest=anova(USReduced,USYearFinal)
USFinalYearTest

# Relevel the year to obtain the gap and confidence interval for each year.
# Refitting the same model with a different reference does not change its fit.
# In-person is the reference arrangement; Experience10=0 means 10 years.
USGap=data.frame()
WorldGap=data.frame()
for(Y in Years){
  USData=USYears
  USData$survey_year=relevel(USData$survey_year,ref=as.character(Y))
  USModel=lm(formula(USYearFinal),data=USData)
  USGap=rbind(USGap,data.frame(Year=Y,Contrast(USModel)))
  
  WorldData=TrendComplete
  WorldData$survey_year=relevel(WorldData$survey_year,ref=as.character(Y))
  WorldModel=lm(formula(Model4),data=WorldData)
  WorldGap=rbind(WorldGap,data.frame(Year=Y,Contrast(WorldModel)))
}
USGap
WorldGap

# With 2023 as reference, the 2026 interaction coefficients measure
# the change in each compensation gap between 2023 and 2026.
ChangeTerms=c("work_arrangementHybrid:survey_year2026",
              "work_arrangementRemote:survey_year2026")
USChange=data.frame(Group=Groups[-1],
                    Change=unname(coef(USYearFinal)[ChangeTerms])*1000,
                    Lower=confint(USYearFinal)[ChangeTerms,1]*1000,
                    Upper=confint(USYearFinal)[ChangeTerms,2]*1000,
                    P=coef(summary(USYearFinal))[ChangeTerms,"Pr(>|t|)"],row.names=NULL)
USChange$AdjustedP=p.adjust(USChange$P,method="holm")
USChange

# Check support for the ten-year prediction in each US year/group.
USRange=aggregate(work_exp~survey_year+work_arrangement,data=USYears,range)
if(any(USRange$work_exp[,1]>10 | USRange$work_exp[,2]<10)){
  warning("Ten years is outside the observed range in at least one US group.")
}
USNew=expand.grid(work_arrangement=factor(Groups,levels=Groups),
                  survey_year=factor(Years,levels=Years),Experience10=0)
USPred=predict(USYearFinal,USNew,interval="confidence")*1000
USPredIndividual=predict(USYearFinal,USNew,interval="prediction")*1000
USPredictions=cbind(USNew,as.data.frame(USPred),
                    IndividualLower=USPredIndividual[,"lwr"],IndividualUpper=USPredIndividual[,"upr"])
USPredictions

png(file.path(TrendFolder,"03_USAdjustedGaps.png"),width=1500,height=900,res=150)
par(mar=c(5,5,4,2))
plot(range(Years)+c(-0.1,0.1),range(c(0,USGap$Lower,USGap$Upper))/1000,type="n",xaxt="n",
     xlab="Survey year",ylab="Difference from in-person (USD, thousands)",
     main="US Salary Gaps at 10 Years of Work Experience",las=1)
axis(1,at=Years); abline(h=0,lty=2)
for(i in 1:2){
  G=subset(USGap,Group==Groups[i+1]); xx=G$Year+(i-1.5)*0.07
  lines(xx,G$Difference/1000,type="b",pch=19,lwd=2,col=LineColors[i+1])
  arrows(xx,G$Lower/1000,xx,G$Upper/1000,angle=90,code=3,length=0.05,col=LineColors[i+1])
}
legend("top",legend=Groups[-1],col=LineColors[-1],lty=1,pch=19,bty="n",horiz=TRUE)
dev.off()

# Q11 - Logistic regression and sensitivity -------------------------------
# Compare against a country/year-specific median rather than one worldwide
# cutoff. Use the untrimmed positive-salary sample for the log sensitivity.
USYears$Benchmark=ave(USYears$salary_usd,USYears$survey_year,FUN=median)
USYears$HighSalary=as.integer(USYears$salary_usd>=USYears$Benchmark)
LogisticAdd=glm(HighSalary~work_arrangement+survey_year+Experience10,
                data=USYears,family=binomial)
LogisticTrend=glm(HighSalary~work_arrangement*survey_year+Experience10,
                  data=USYears,family=binomial)
LogisticTest=anova(LogisticAdd,LogisticTrend,test="Chisq")
summary(LogisticTrend)
exp(coef(LogisticTrend))
USProbabilities=cbind(USNew,Probability=predict(LogisticTrend,USNew,type="response"))
USProbabilities

USYearsRaw=droplevels(subset(TrendRaw,country=="United States of America" &
                               is.finite(work_exp) & work_exp>=0 & work_exp<=60))
USYearsRaw$LogSalary=log(USYearsRaw$salary_usd)
USLogAdd=lm(LogSalary~work_arrangement+survey_year+Experience10,data=USYearsRaw)
USLogTrend=lm(LogSalary~work_arrangement*survey_year+Experience10,data=USYearsRaw)
USLogTest=anova(USLogAdd,USLogTrend)
summary(USLogTrend)

png(file.path(TrendFolder,"04_USModelDiagnostics.png"),width=1500,height=1100,res=150)
par(mfrow=c(2,2),mar=c(4,4,3,1)); plot(USYearFinal); dev.off()
png(file.path(TrendFolder,"05_USLogDiagnostics.png"),width=1500,height=1100,res=150)
par(mfrow=c(2,2),mar=c(4,4,3,1)); plot(USLogTrend); dev.off()

TrendTests=data.frame(Test=c("Unadjusted year interaction","Worldwide adjusted year interaction",
                             "Worldwide adjusted linear year interaction","US adjusted year interaction",
                             "US experience interaction","US logistic year interaction","US log salary year interaction"),
                      P=c(YearTest[2,"Pr(>F)"],AdjustedYearTest[2,"Pr(>F)"],
                          LinearTrendTest[2,"Pr(>F)"],USYearTest[2,"Pr(>F)"],USExperienceTest[2,"Pr(>F)"],
                          LogisticTest[2,grep("^Pr",names(LogisticTest))[1]],USLogTest[2,"Pr(>F)"]))
TrendTests=rbind(TrendTests,data.frame(
  Test=c("Complete-case unadjusted year interaction","US final model year interaction"),
  P=c(CompleteYearTest[2,"Pr(>F)"],USFinalYearTest[2,"Pr(>F)"])))
TrendTests
cat("H0: Adjusted compensation gaps are constant across survey years.\n")
if(AdjustedYearTest[2,"Pr(>F)"]<alpha){
  cat("Reject H0: at least one adjusted worldwide gap differs by year.\n")
}else{
  cat("Fail to reject H0: insufficient evidence of changing adjusted worldwide gaps.\n")
}
TrendQuality=data.frame(Model=c("Work arrangement and year","Add experience","Add country","Add year interaction"),
                        N=rep(nrow(TrendComplete),4),
                        AdjustedR2=c(summary(Model1)$adj.r.squared,summary(Model2)$adj.r.squared,
                                     summary(Model3)$adj.r.squared,summary(Model4)$adj.r.squared))
TrendQuality

# Model comparison and logistic regression graphs for the presentation.
png(file.path(TrendFolder,"06_ModelComparison.png"),width=1500,height=900,res=150)
par(mar=c(6,5,4,2))
R2=TrendQuality$AdjustedR2*100
Bars=barplot(R2,names.arg=c("Arrangement + year","+ Experience","+ Country","+ Interaction"),
             col="steelblue",ylim=c(0,max(R2)+10),ylab="Adjusted R-squared (%)",
             main="Regression Model Comparison",cex.names=0.85)
text(Bars,R2+2,labels=paste0(round(R2,2),"%"))
dev.off()

ProbabilityMatrix=with(USProbabilities,tapply(Probability,list(survey_year,work_arrangement),mean))*100
png(file.path(TrendFolder,"07_LogisticProbability.png"),width=1500,height=900,res=150)
par(mar=c(5,5,4,2))
matplot(Years,ProbabilityMatrix,type="b",pch=19,lty=1,lwd=2,col=LineColors,
        xaxt="n",ylim=c(0,70),main="Probability of At or Above Median Compensation",
        xlab="Survey year",ylab="Estimated probability (%)")
axis(1,at=Years)
legend("top",legend=Groups,col=LineColors,lty=1,pch=19,horiz=TRUE,bty="n")
dev.off()

# Optional comparison with the original run

GapCheck="Skipped: reference file not found"
ModelCheck="Skipped: reference file not found"

if(file.exists("reference_results/07_USAdjustedGaps.csv")){
  ReferenceGaps=read.csv("reference_results/07_USAdjustedGaps.csv")
  
  GapCheck=all.equal(USGap$Difference,
                     ReferenceGaps$Difference,
                     tolerance=1e-6)
}

if(file.exists("reference_results/13_ModelComparison.csv")){
  ReferenceModels=read.csv("reference_results/13_ModelComparison.csv")
  
  ModelCheck=all.equal(TrendQuality$AdjustedR2,
                       ReferenceModels$AdjustedR2,
                       tolerance=1e-6)
}

print(GapCheck)
print(ModelCheck)
# Keep the key output tables and two concise summaries.
write.csv(Comparison,"Final_Results/AdjustedDifferences.csv",row.names=FALSE)
write.csv(USGap,file.path(TrendFolder,"USAdjustedGaps.csv"),row.names=FALSE)
write.csv(USChange,file.path(TrendFolder,"USGapChange.csv"),row.names=FALSE)
write.csv(TrendQuality,file.path(TrendFolder,"ModelComparison.csv"),row.names=FALSE)
write.csv(TrendTests,file.path(TrendFolder,"TrendTests.csv"),row.names=FALSE)
write.csv(USPredictions,file.path(TrendFolder,"USPredictions.csv"),row.names=FALSE)

capture.output({
  print(SalarySummary); print(SalaryPercent); print(Tests); print(Comparison)
  print(USFullResults); print(LogRatios); print(PredictionTable); print(ModelQuality)
},file="Final_Results/Presentation_Results.txt")
capture.output({
  print(Before); print(Cutoffs); print(TrendCounts); print(TrendMedians)
  print(TrendTests); print(TrendQuality); print(USGap); print(WorldGap)
  print(USChange); print(USPredictions); print(USProbabilities)
  print(CompleteYearTest); print(USFinalYearTest)
  cat("Reference gap and R-squared checks:\n"); print(GapCheck); print(ModelCheck)
},file=file.path(TrendFolder,"Trend_Results.txt"))
cat("Finished. Review Final_Results and the diagnostic plots.\n")
