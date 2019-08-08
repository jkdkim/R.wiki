`

#semi project -공간유형에 따른 범죄 발생연관 분석
getwd()
setwd("C:\\Users\\kim tae hoon\\Downloads\\R_관련\\semitoday (1)")
options(stringsAsFactors = F)
crime<-read.csv("crime_2016.csv",header = T)

str(crime)

#csv file에서 2:37열의 char->num변환 함수 작성

crime_str <- crime[1:2]
crime_num <- crime[3:37]
str(crime_num) # 'data.frame':	38 obs. of  35 variables:

num_pro <- function(x){
  library(stringr)
  tem <- str_replace_all(x, '\\,','')
  num <- as.numeric(tem)
  return(num)
}

#함수적용
crime_num_result <- apply(crime_num, 2, num_pro)
str(crime_num_result) # num [1:38, 1:35]

crime_df <- cbind(crime_str, crime_num_result)
str(crime_df)



#결측지 제거 및 저장
crime<-na.omit(crime_df)
str(crime)
head(crime)
crime[,-37]
head(crime)
crime<-crime[-10,-37]
write.csv(crime,'crime_num.csv',row.names = F)
#crime<-read.csv('crime_num.csv')
str(crime)
#--------------------------------------------------------------------------

bom<-crime$범죄대분류
d<-cbind(house,bom)
str(d)
f<-rbind(house,bom)
barplot(d,col = rainbow(8))
bom
barplot()

crime
str(crime)

max(crime$아파트.연립다세대)
table(crime$범죄중분류,crime$아파트.연립다세대)

a<-c("아파트.연립다세대", "단독주택","고속도로","노상","백화점"           
   ,"슈퍼마켓"          ,"편의점"            ,"대형할인매장"      ,"상점"             
   ,"시장.노점"         ,"숙박업소.목욕탕"   ,"유흥접객업소"      ,"사무실"           
   , "공장"              ,"공사장.광산"       ,"창고"              ,"역.대합실"        
   , "지하철"            ,"기타표통수단내"    ,"흥행장"            ,"유원지"           
   , "학교"              ,"금융기관"          ,"의료기관"          ,"종교기관"         
   , "산야"              ,"해상"              ,"부대"              ,"구금장소"         
   , "공지"               ,"주차장"            ,"공중화장실"        ,"피씨방"           
)

str(crime)
summary(crime)
head(crime)
library(arules)
tran<-read.transactions("crime_num.csv",format = "basket",sep=",")
tran

str(crime)
crime[1,]
str(crime[1,])

plot(crime[1,])
ss<-as(crime[1,],"matrix")
barplot(ss)
ss<-na.omit(ss)
ss
rule<-apriori(tran,parameter = list(supp=0.1,conf=0.1))
rule
inspect(rule)

dd<-dist(crime[,-3])
dd
head(dd)

hhc<-hclust(dd)
hhc
plot(hhc,hang = -1)

rect.hclust(hhc,k=2,border = "GREEN")

ist(crime,method = "euclidean")
hc<-hclust(dist)
plot(hc)





hist(crime$아파트.연립다세대)
length(crime_house)
str(crime)

str(crime)
#각 열의 자료 수치를 vector 화 를 위한 변환
crime_house<-crime$아파트.연립다세대
crime_house2<-crime$단독주택
crime_office<-crime$사무실
crime_depart<-crime$백화점
crime_super<-crime$슈퍼마켓
crime_combi<-crime$편의점
crime_ent<-crime$유흥접객업소
crime_pc<-crime$피씨방
crime_parkinglot<-crime$주차장
crime_toilet<-crime$공중화장실
crime_mt<-crime$산야
crime_fac<-crime$공장
row.names(crime)
head(crime)
#벡터에서 index값 리턴

name<-c("kim","lee","choi","park")
name
which(crime=='폭행')
head(crime)

ifelse(max(crime$아파트.연립다세대),crime[])
crime[1,2]

head(crime)


crime[1,1]
crime[2,1]
crime[3,1]
makeChart<-function(x){
  names(x)<-c('강제추행','사기','상해','절도범죄','특별경제범죄','폭력행위','폭행','협박','횡령')
  
  
  barplot(x, ylim=c(0,13000),  
          col=rainbow(8), main =" 공장 범죄 발생 유형 2017") 
  
}


makeChart(crime_fac)


crime_mt
crime_toilet

crime$아파트.연립다세대

crime_house[3]


str(crime_house2)



#max(crime$아파트.연립다세대)
#crime$아파트.연립다세대
#crime$아파트.연립다세대<-as.numeric(crime$아파트.연립다세대)
#head(cimrev)
#str(crime)
#crime_house<-ifelse(is.na(crime$아파트.연립다세대),mean,crime$아파트.연립다세대)
#head(crime_house)

length(crime)
crime[,4]
str(crime[,4])
str(crime$아파트.연립다세대)

crime[,5]<-as.numeric(crime[,5])
a<-crime[1:9,]
x<-a[,4]
x
y<-a$범죄중분류
y
df<-table(y,x)
df

pie(df)
graphics.off()
par("mar")
par(mar=c(1,1,1,1))
plot(df)
table(y)

head(crime)
#nu<-function(x){
 
 # i<-c(3:37)


#for (n in 3:37) {
#  cat(n,"번열","\n")
#  x[,n]<-ifelse(is.na(x[,n]),0,x[,n])
#  cat(n,"열 변환",str(x[,n]),"\n")
  #x[,n]<-as.numeric(gsub(x[,n]))
 # x[,n]<-as.numeric(x[,n])
#  cat("숫자??:",is.numeric(x[,n]))
#}

  
    
#}
nu(crime)
str(crime)


str(crime$아파트.연립다세대)


crime[,4]<-ifelse(is.na(crime[,4]),0,crime[,4])
crime[,4]<-as.numeric(crime[,4])



head(crime)

str(crime)



str(crime[,4])
#teens$age <- ifelse(is.na(teens$age), avg, teens$age)
as.data.frame(type=crime$범죄대분류,area=v)


re<-table(crime$범죄대분류,crime$아파트.연립다세대)

head(re)
str(crime$아파트.연립다세대)
a<-crime[1,4]
str(a)
names(crime[4])#주거유형 중아파트.연립다세대
names(crime[1])#범죄유형 
crime[1,1]  #강력범죄

getwd()


library(arules)
tran<-read.transactions("crimeTop3.txt",format ="basket",sep=",")



tran
inspect(tran)

astran2<-apriori(tran)
astran2
#top5 desc
inspect(head(sort(astran2,by="lift"),5))
#    lhs            rhs    support   confidence lift     count
#[1] {상해}      => {사기} 0.1666667 1.0000000  1.090909  2   
#[2] {절도}      => {사기} 0.5833333 1.0000000  1.090909  7   
#[3] {절도,협박} => {사기} 0.1666667 1.0000000  1.090909  2   
#[4] {절도,폭행} => {사기} 0.3333333 1.0000000  1.090909  4   
#[5] {}          => {사기} 0.9166667 0.9166667  1.000000 11   

data("Adult")
head(Adult)

rule<-apriori(tran,parameter = list(supp=0.2,conf=0.90))
inspect(rule)

install.packages("arulesViz")
library(arulesViz)
plot(rule,method = "graph", control = list(type="items"))

cctv_read<-read.csv("cctv_data.csv",header = T)
str(cctv_read)
class(cctv_read)
head(cctv_read)

cctv_read2<-cctv_read[,-c(3,9:13)]
str(cctv_read2)
head(cctv_read2)

cctv_tem<-cctv_read2$카메라대수
cctv_camera<-as.numeric(cctv_tem)
str(cctv_camera)
cctv_read2$cctv_camera<-as.numeric(cctv_tem)
str(cctv_read2)
head(cctv_read2)
`