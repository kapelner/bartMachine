#!/usr/bin/env Rscript
# Written AFTER the results of analyze.R were seen, to understand them; it is no part of the rule. The mean log density turned out to be ruled by a few splits (a missed
# response where s(x) is tiny), so here are medians and trimmed means over the problems, how often each value is better, and which splits are behind the means.
# Usage: Rscript after.R <directory with the records of study.R> [> results_after.txt]
f<-list.files(commandArgs(TRUE)[1],"rds$",rec=TRUE,full=TRUE); r<-do.call(rbind,lapply(f,readRDS)); r$key<-paste(r$id,r$rep)
p<-function(sd,t=50,v=50){a<-if(is.na(sd))r[r$variance_trees==0&r$num_trees==t,]else r[r$num_trees==t&r$variance_trees==v&r$sd%in%sd,];a[order(a$key),]}
se<-function(x)sd(x)/sqrt(length(x))
cat("== r_cpu and forestfires, paired over the splits\n"); for(id in c("real-r_cpu","real-r_forestfires"))for(t in c(50,200))for(v in c(.3,.5,.75,1,2)){a<-p(v,t);b<-p(1.5,t);i<-a$id==id;x<-log(a$rmse/b$rmse)[i];y<-(a$ln-b$ln)[i];cat(sprintf("%s %d %.2f RMSE %.3f (%.3f) median %.3f; ln %.1f (%.1f) median %.1f\n",id,t,v,exp(mean(x)),se(x),exp(median(x)),mean(y),se(y),median(y)))}
cat("== splits whose mean log density (x 100) is 300 or more below the constant variance's\n"); h<-p(NA);for(t in c(50,200)){h<-p(NA,t);for(v in c(.3,.5,.75,1,1.5,2)){a<-p(v,t);bad<-a$ln-h$ln< -300;cat(t,v,sum(bad),":",paste(names(table(a$id[bad])),table(a$id[bad]),collapse=", "),"\n")}}
cat("== and 300 above\n");h<-p(NA);for(v in c(.3,.75,1.5)){a<-p(v);bad<-a$ln-h$ln>300;cat(v,sum(bad),":",paste(names(table(a$id[bad])),table(a$id[bad]),collapse=", "),"\n")}
cat("== by problem: medians, trimmed 10%, shares\n")
for(part in c("choice","confirm","both"))for(t in c(50,200))for(v in c(NA,.3,.5,.75,1,2)){a<-p(v,t);b<-p(1.5,t);k<-if(part=="both")TRUE else a$part==part
 g<-function(k2){m<-tapply((a$ln-b$ln)[k2],a$id[k2],mean);w<-tapply(log(a$rmse/b$rmse)[k2],a$id[k2],mean);sprintf("ln median %.2f trimmed %.2f higher in %d of %d; RMSE median %.3f lower in %d",median(m),mean(m,trim=.1),sum(m>0),length(m),exp(median(w)),sum(w<0))}
 cat(part,t,if(is.na(v))"const"else v,"| all:",g(k&TRUE),"| real:",g(k&a$group=="real"),"\n")}
