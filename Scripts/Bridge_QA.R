# Rscript Bridge_QA.R survey.csv [tab20_zcta520_county20_natl.txt]
# Optional Census 2020 ZCTA relationship table (ZIP proxy only):
# https://www2.census.gov/geo/docs/maps-data/data/rel2020/zcta520/tab20_zcta520_county20_natl.txt
# Aggregate diagnostics only. Never commit the CSV, live URLs or open responses.
# Base R. Use the numeric Qualtrics CSV with all three header rows,
# display order, embedded fields, and comma-delimited multiple selections.
# Keep inputs and any respondent-level output in restricted storage.
args <- commandArgs(trailingOnly=TRUE)
file <- if (length(args)) args[1] else file.choose()
raw <- read.csv(file, colClasses="character", check.names=FALSE, na.strings="",
                fileEncoding="UTF-8-BOM", comment.char="", strip.white=TRUE)
stopifnot(!anyDuplicated(names(raw)), grepl("ImportId",raw[2,1]),
          all(c("RESPONDENT_ID","ResponseId","attn1","Finished","TransitionCondition",
                "Q_TerminateFlag","FL_19_DO","Duration (in seconds)") %in% names(raw)))
raw <- raw[-(1:2),]
num <- function(x) as.numeric(x)
split1 <- function(x,sep=",") if(is.na(x)) character() else trimws(strsplit(x,sep,fixed=TRUE)[[1]])
exact <- function(x,codes) vapply(x,function(z) identical(sort(split1(z)),sort(as.character(codes))),logical(1))
test <- raw$Status != "0" | grepl("^test[-_]",raw$RESPONDENT_ID,ignore.case=TRUE)
cat("Rows / tests or nonstandard Status:",nrow(raw),sum(test),"\n")
r <- raw[!test,]
stopifnot(all(r$Finished %in% 0:1),all(na.omit(r$consent) %in% c(1,3)),
          !anyNA(r$RESPONDENT_ID), !anyDuplicated(r$ResponseId))
r <- r[order(r$StartDate,r$RecordedDate),]
eligible <- with(r,consent %in% 1 & num(age)>=18 & num(age)<=110 &
                   resident %in% 2 & citizen %in% 2 & exact(attn1,c(3,6)))
stopifnot(!anyNA(eligible))
screen <- r$Q_TerminateFlag %in% "Screened"
print(table(eligible,screen,finished=r$Finished))
stopifnot(!any(screen & eligible),!any(!screen & !eligible & r$Finished=="1"))
e <- r[eligible,]
cat("Repeated panel IDs / repeated eligible:",sum(duplicated(r$RESPONDENT_ID)),sum(duplicated(e$RESPONDENT_ID)),"\n")
e <- e[!duplicated(e$RESPONDENT_ID),]
d <- e[e$Finished=="1",]
n <- nrow(d)
cat("Eligible / completes / eligible breaks:",nrow(e),n,nrow(e)-n,"\n")
stopifnot(n>0)
seconds <- num(d[["Duration (in seconds)"]])
stopifnot(all(seconds>0))
crit <- unlist(lapply(1:4,function(i) paste0("crit_dim",i,"_",1:3)))
numericMatrix <- function(cols) as.matrix(data.frame(lapply(d[cols],num),check.names=FALSE))
C <- numericMatrix(crit)
M <- matrix(NA_real_,n,13,dimnames=list(NULL,paste0("CES",1:13)))
seen <- matrix(0,n,13)
for(p in 1:3){
  stem <- paste0("ces_support_oppose_",p,"_")
  Z <- numericMatrix(paste0(stem,1:13))
  shown <- t(vapply(d[[paste0(stem,"DO")]], function(s){
    ids <- as.integer(split1(s,"|"))
    stopifnot(length(ids)==c(5,4,4)[p],!anyDuplicated(ids),all(ids %in% 1:13))
    1:13 %in% ids
  },logical(13)))
  stopifnot(!any(!shown & !is.na(Z)))
  seen <- seen+shown
  M[shown] <- Z[shown]
}
stopifnot(all(seen==1),all(na.omit(c(M)) %in% 1:2),all(na.omit(c(C)) %in% 1:7))
cat("Screener dispositions\n")
print(with(r[screen,],table(ifelse(consent==3,"consent",ifelse(num(age)<18|num(age)>110,
 "age",ifelse(resident!=2|citizen!=2,"residency/citizenship","attention"))))))
cat("Minutes, untrimmed\n")
print(round(quantile(seconds/60,c(0,.1,.25,.5,.75,.9,.95,1)),2))
print(c(mean=mean(seconds)/60,under10=sum(seconds<600),over60=sum(seconds>3600),
        over10hours=sum(seconds>36000),under3=sum(seconds<180)))
# All checks below apply only to eligible completed cases.
block <- strsplit(d$FL_19_DO,"|",fixed=TRUE)
expected <- c("CESImmigrationItems—SelectAll","CESImmigrationItems—Support/Oppose",
              "NORCImmigrationItems","ImmigrationCriterionItems")
stopifnot(all(vapply(block,function(x)identical(sort(x),sort(expected)),logical(1))))
cat("Number of block permutations:",length(unique(d$FL_19_DO)),"\n")
print(table(vapply(block,head,character(1),1)))
for(x in strsplit(d$ImmigrationCriterionItems_DO,"|",fixed=TRUE)){
 stopifnot(length(x)==15,identical(x[c(1,6,11)],paste0("crit_intro",1:3)),
           identical(sort(x[-c(1,6,11)]),sort(crit)))
}
pol <- as.character(c(1:11,14))
S <- matrix(NA_real_,n,12,dimnames=list(NULL,paste0("check",pol)))
for(i in seq_len(n)){
 shown <- character()
 for(p in 1:2){
   key <- paste0("ces_selectall_",p)
   ids <- split1(d[[paste0(key,"_DO")]][i],"|")
   none <- as.character(11+p)
   sel <- split1(d[[key]][i])
   stopifnot(length(ids)==7,tail(ids,1)==none,all(sel %in% ids),
             !(none %in% sel && length(sel)>1),!anyDuplicated(sel))
   shown <- c(shown,ids[1:6])
   if(length(sel)) S[i,match(ids[1:6],pol)] <- as.integer(ids[1:6] %in% sel)
 }
 stopifnot(identical(sort(shown),sort(pol)))
}
N <- numericMatrix(paste0("norc_imm",1:6))
stopifnot(all(na.omit(c(N)) %in% 1:2))
cat("All display and choice checks passed. Missing item responses by battery\n")
print(sapply(list(checklist=S,grid=M,NORC=N,criterion=C),function(z)sum(is.na(z))))
routes <- with(d,cbind(pid3 %in% 1,pid3 %in% 2,pid3 %in% 3:4,registered %in% 2))
answers <- !is.na(as.matrix(d[c("pid_dstr","pid_rstr","pid_lean","turnout2026")]))
print(rbind(unexpected=colSums(answers & !routes),skipped=colSums(!answers & routes)))
state <- sprintf("%02d",num(d$state_fips))
f <- d$county_fips
zip <- d$zip_current
print(c(states=length(unique(na.omit(d$state_fips))),county=sum(!is.na(f)),zip=sum(!is.na(zip)),
        both=sum(!is.na(f)&!is.na(zip)),neither=sum(is.na(f)&is.na(zip)),
        badCounty=sum(!is.na(f)&(!grepl("^[0-9]{5}$",f)|substr(f,1,2)!=state)),
        badZip=sum(!is.na(zip)&!grepl("^[0-9]{5}$",zip))))
if(length(args)>1){
 ref <- read.delim(args[2],sep="|",colClasses="character",quote="",fileEncoding="UTF-8-BOM")
 z <- ref$GEOID_ZCTA5_20
 both <- !is.na(f)&!is.na(zip)
 print(table(ifelse(!both,"incomplete",ifelse(!zip %in% z,"no ZCTA",
      ifelse(paste(zip,f) %in% paste(z,ref$GEOID_COUNTY_20),"overlap","review")))))
}
cat("Sample counts. Categories are survey responses, not vendor profiles.\n")
print(table(cut(num(d$age),c(18,25,35,45,55,65,Inf),right=FALSE)))
print(table(d$gender,useNA="ifany"))
print(table(cut(num(d$education),c(0,2,4,6)),useNA="ifany"))
print(table(vapply(d$race,function(x){
 a <- split1(x)
 if(!length(a)) return("missing")
 if("3" %in% a) return("Hispanic")
 if(length(a)>1) return("Other/multiple")
 switch(a,"1"="Asian","2"="Black","7"="White","Other/multiple")
},character(1))))
print(table(d$pid3,useNA="ifany"))
print(table(with(d,ifelse(pid3 %in% 1 | pid_lean %in% 1,"D",
  ifelse(pid3 %in% 2 | pid_lean %in% 2,"R",ifelse(pid_lean %in% 3,"Neither","missing"))))))
cat("Attention 2 passes, low captcha (<.5), missing captcha\n")
print(c(sum(exact(d$attn2,c(1,4))),sum(num(d$Q_RecaptchaScore)<.5,na.rm=TRUE),sum(is.na(d$Q_RecaptchaScore))))
# Original positions for diagnostics. For matched items, nonselection is not opposition.
print(round(data.frame(selected=colMeans(S[,c(1,2,9)],na.rm=TRUE),
                       support=unname(colMeans(M[,1:3]==1,na.rm=TRUE)),
                       phi=diag(cor(S[,c(1,2,9)],2-M[,1:3],use="pairwise.complete.obs"))),3))
# Key all measures toward more permissive attitudes for descriptive checks.
# Grid items 8 (spending + wall) and 9 (package) are multi-component.
# Exclude mixed package 9 from scale. Checklist positions 1,8,11 are permissive.
G <- M-1
G[,c(1,6)] <- 1-G[,c(1,6)]
K <- 1-S
K[,c(1,8,11)] <- S[,c(1,8,11)]
D <- (C-1)/6
rev <- c(1,2,4,6,9,10)
D[,rev] <- 1-D[,rev]
alpha <- function(x){
 x <- na.omit(x)
 k <- ncol(x)
 k/(k-1)*(1-sum(apply(x,2,var))/var(rowSums(x)))
}
scales <- list(check=K,grid=G[,-9],norc=2-N,criterion=D)
for(i in 1:4) scales[[paste0("dim",i)]] <- D[,3*i-2:0]
cat("Exploratory raw alpha, then cross-scale correlations\n")
print(round(sapply(scales,alpha),3))
print(round(cor(sapply(scales,rowMeans,na.rm=TRUE),use="pairwise.complete.obs"),2))
cat("Original item counts by response position (checklist: 0/1)\n")
for(x in list(S,M,N,C)) print(t(apply(x,2,function(y)table(factor(y,levels=0:7)))))
cat("Matched proposals in checklist order (1, 2, 9), common denominators\n")
for(i in 1:3){
 a <- S[,c(1,2,9)[i]]
 b <- 2-M[,i]
 print(table(selected=a,supported=b,useNA="ifany"))
}
cat("Age vs. birth year. Positive gap of 1 or 0 is consistent.\n")
print(table(num(substr(d$StartDate,1,4))-num(d$born)-num(d$age),useNA="ifany"))
print(c(missing_weather=sum(is.na(d$check_openended1)),missing_snack=sum(is.na(d$check_openended2)),
        duplicate_flags_present=sum(!is.na(d$Q_DuplicateRespondent))))
