#CH 1 Veg Survey

### switch jones/ruggles order in graphs to ruggles/jones

#add packages, graph, reshape data, afex, data anlysis
#library(ggplot2)
library(gplots)
library(reshape2)
library(afex)
#library(lubridate)
library(vegan)
library(remotes)
library(readxl)
#library(dplyr)
library(tidyr)
library(tidyverse)
library(ggpubr)
library(ggordiplots)
library(prabclus)
#might not need, graph color
library(RColorBrewer)

##########Col names with space and . dont match???
#print(gsub("."," ",colnames(RugSurvey.matrix)))

#import data sets
#Jones data
jones<- read.csv("~/RecoveredDocs/School/Research/Data/Ch1VegSurvey/CVNPVegSurvey2022 - CleanR.csv", header=TRUE, na.strings=NA)
#str(jones)
#summary(jones)
#View(jones)

#clean Jones data, combine tabs, combine and filter categories, get rid of duplicates and NAs, get rid of plots with less 3 plants
#ONLY NEED FIRST 16 cols
jones<-jones[,c(1:13,15:16)]
#rename columns to be more accurate
names(jones) <- c("Plot","Family","Genus","Species","CommonName","CoverClass","PlantStatus","PlantType","Date","Location","SiteAge","YearReclaimed","CompactionStatus","Site Size (ha)","SeededSpecies")
#Imported all the data as characters, gonna need factors to proceed. We can worry about numeric data later
#rename site and date to be more accurate
jones$Location <- gsub("Cleveland Trust","Cleveland Trust (2012)",jones$Location)
jones$Location <- gsub("Dover","Dover (2001)",jones$Location)
jones$Location <- gsub("Snowville","Snowville (1999)",jones$Location)
jones$Location <- gsub("Hines Hill","Hines Hill (1991)",jones$Location)
jones$Location <- gsub("Rockside Road","Rockside Road (1984)",jones$Location)
col_names <- names(jones)
jones[,col_names] <- lapply(jones[,col_names] , factor)
#looks like there's still some "?" to deal with
jones[] <- lapply(jones, function(x) as.factor(gsub("[?,]", "", x)))
#delete all bareground observations   DELETED ALL DATA????? FIXED wrong col name
jones<-jones[which(jones$`CommonName`!="Bare Ground"),]
#convert cover class to numeric so we can do stuff with it
jones$`CoverClass`<-as.numeric(jones$`CoverClass`)
#now we should be ready to reshape the data  NEED TO DO THIS IF ALREADY FORMATTED?????? doesnt seem like it
jones.cross<-dcast(jones, Location+Plot+SiteAge+CompactionStatus+YearReclaimed~CommonName, 
                   value.var ="CoverClass", fun.aggregate = max, fill=0)
#excellent- now we can do an identical analysis to Ruggles
#but wait, there are two points (one site, one species) that are WAY OFF the rest of the NMDS below, looks like we need to filter
#which plots only 1?
rowSums(jones.cross[ ,6:190]!=0) #a couple lots with only 1 species
jones.cross.1<-jones.cross[which((rowSums(jones.cross[,6:190]!=0)>2)),] #need to have at least 3 species in the plot
#View(jones.cross.1)
#also need to eliminate plants reported only from one plot
keep.plants<-ifelse(as.list(colSums(jones.cross.1[,6:190]!=0))>1, TRUE, FALSE) #several species reported in only 1 plot
#add column with names jones and ruggles
jones.cross.1$Surveyor<-"Jones"
#snip data into plant com matrix and context data frames
jones.matrix<-jones.cross.1[,6:191]
jones.matrix1<-jones.matrix[,keep.plants]
jones.env<-jones.cross.1[,c(1:5,191)]



#tom ruggles data
RugSurvey<- read.csv("~/RecoveredDocs/School/Research/Data/Ch1VegSurvey/TRuggles Data 2018 UpdatedCSV.csv", header=TRUE, na.strings=NA)
#rename columns to be more accurate BUT ONLY THE FIRST 4????
#names(RugSurvey) <- c("Location","SiteAge","Date","Plot") DO I CARE ABOUT THE OTHER ONES????
#rename site and date to be more accurate
RugSurvey$Location <- gsub("Cleveland Trust","Cleveland Trust (2012)",RugSurvey$Location)
RugSurvey$Location <- gsub("Dover","Dover (2001)",RugSurvey$Location)
RugSurvey$Location <- gsub("Snowville","Snowville (1999)",RugSurvey$Location)
RugSurvey$Location <- gsub("Hines Hill","Hines Hill (1991)",RugSurvey$Location)
RugSurvey$Location <- gsub("Rockside Road","Rockside Road (1984)",RugSurvey$Location)
#col_names_Rug <- names(RugSurvey)
#RugSurvey[,col_names_Rug] <- lapply(RugSurvey[,col_names_Rug] , factor)
#FIX periods worked
names(RugSurvey)<-gsub("\\.","",names(RugSurvey))
names(RugSurvey)<-gsub("\\-","",names(RugSurvey))
names(RugSurvey)<-gsub("\\'","",names(RugSurvey))
#str(RugSurvey)
#summary(RugSurvey)
#View(RugSurvey)
#clean toms data
#####change col names
#add column with names jones and ruggles
RugSurvey$Surveyor<-"Ruggles"
#snip data into plant com matrix and context data frames
RugSurvey.matrix<-RugSurvey[,14:91]
#names(RugSurvey)
RugSurvey.env<-RugSurvey[,c(1:13,92)]
#View(RugSurvey.matrix)
#View(RugSurvey.env)


#jones data with toms analysis
#### keep site labels? or add key? or put in figure explanation

#IGNORE TOM RUGGLES NMDS
#RugSurvey.ord<-metaMDS(RugSurvey.matrix, distance='bray') #bray curtis distence on presence-absence is Sørensen distance
#RugSurvey.ord
#plot(RugSurvey.ord)
#plot(RugSurvey.ord, disp='sites', type="n")
#points(RugSurvey.ord, display="sites", select=which(RugSurvey$Location=="Cleveland Trust (2012)"), pch=19, col="darkblue")
#points(RugSurvey.ord, display="sites", select=which(RugSurvey$Location=="Dover (2001)"), pch=20, col="darkorange")
#points(RugSurvey.ord, display="sites", select=which(RugSurvey$Location=="Hines Hill (1991)"), pch=21, col="yellow3")
#points(RugSurvey.ord, display="sites", select=which(RugSurvey$Location=="Rockside Road (1984)"), pch=22, col="darkgreen")
###### legend put in different order, by compact or age???
###par(xpd=TRUE)
###legend(x=2,y=1,legend=c("Cleveland Trust","Dover","Hines Hill","Rockside Road"),bty="n",fill=c("darkblue", "darkorange", "yellow3", "darkgreen"))
#ordiellipse(RugSurvey.ord, RugSurvey$Location, draw="polygon", col=c("darkblue", "darkorange", "yellow3", "darkgreen"), kind="se",
#           conf=0.999, label=FALSE)

#IGNORE jones NMDS
#jones.ord<-metaMDS(jones.matrix1, distance='bray') #bray curtis distance 
#jones.ord
#plot(jones.ord)
###ok, now to get fancy. The jones NMDS1 axis is showing an a reflection of the ruggles. Let's force it the other direction
#jones.ord$points[,1]<-(-1*jones.ord$points[,1])
#plot(jones.ord, disp='sites', type="n")
#ordihull(jones.ord, jones.env$CompactionStatus, draw="polygon", col=c("grey75", "white"),label=FALSE)
#legend(x=-2.5,y=1,legend=c("Ripped","Compacted"),bty="n",fill=c("grey75", "white"))
#points(jones.ord, display="sites", select=which(jones.env$Location=="Cleveland Trust (2012)"), pch=19, col="darkblue")
#points(jones.ord, display="sites", select=which(jones.env$Location=="Dover (2001)"), pch=20, col="darkorange")
#points(jones.ord, display="sites", select=which(jones.env$Location=="Hines Hill (1991)"), pch=21, col="yellow3")
#points(jones.ord, display="sites", select=which(jones.env$Location=="Rockside Road (1984)"), pch=22, col="darkgreen")
#points(jones.ord, display="sites", select=which(jones.env$Location=="Snowville (1999)"), pch=18, col="darkred")
###text(jones.ord, display="species", col="red", pch=1, cex=0.5)
###par(xpd=TRUE)
###legend(x=1.1,y=1,legend=c("Cleveland Trust (2012)","Dover (2001)","Hines Hill (1991)","Rockside Road (1984)","Snowville (1999)"),bty="n",fill=c("darkblue", "darkorange", "yellow3", "darkgreen","darkred"))
#ordiellipse(jones.ord, jones.env$Location, draw="polygon", col=c("darkblue", "darkorange", "yellow3","darkgreen", "darkred"), kind="se", 
#           conf=0.999, label=FALSE)




#comparing both datasets



#change jones to presence not abundance ALREADY DONE IN jones.cross.1????
#command in vegan to switch, binary=true?
jonesPres<-jones.cross.1[,c(1:191)]%>%mutate_if(is.numeric,~1*(.>0))
#FIX spaces worked NEED TO REMOVE PERIODS TOO
names(jonesPres)<-gsub("\\ ","",names(jonesPres))
names(jonesPres)<-gsub("\\.","",names(jonesPres))
names(jonesPres)<-gsub("\\-","",names(jonesPres))
names(jonesPres)<-gsub("\\'","",names(jonesPres))
#View(jonesPres)

#combine jones and tom datasets
###### ADD ALL IDed PLANTS TO COMBINED!!!!
#add column with names jones and ruggles
RugSurvey$age<-NULL
jonesPres$SiteAge<-NULL
#jonesPres$Surveyor<-"Jones"
#RugSurvey$Surveyor<-"Ruggles"
#View(RugSurvey)
names(RugSurvey)
names(jonesPres)
MergeSurvey<-bind_rows(jonesPres,RugSurvey)
#View(MergeSurvey)
names(MergeSurvey)
#####RE ADD SURVEYOR, ALL COL #S BELOW NEED TO BE CHANGED!!!!!!
#SurveyorCol<-MergeSurvey[,c(191)]
#SurveyorCol
#keep
#MergeSurvey$CompactionStatus<-NULL
MergeSurvey$YearReclaimed<-NULL
MergeSurvey$Group <- with(MergeSurvey, interaction(Surveyor,Location, sep = ": "))
##### NOT working treating SurveyorCol as value not data object?
#MergeSurvey<-bind_rows(SurveyorCol,MergeSurvey)
#get rid of NAs problem???? why does this get rid of NA/0s?
####original
#CleanMergeSurvey<-MergeSurvey[,colSums(is.na(MergeSurvey))==0]
#none of these work so far
#CleanMergeSurvey<-MergeSurvey[is.na(MergeSurvey)]<-0
#CleanMergeSurvey<-lapply(MergeSurvey, function(col) {replace(col, is.na(col), 0)})
MergeSurvey[is.na(MergeSurvey)]<-0
#CleanMergeSurvey <- replace(MergeSurvey, is.na(MergeSurvey), 0)
#View(CleanMergeSurvey)
#get rid of tim and smooth vetch, any unknowns/not matching
#########WHY DOES IT KEEP GETTING RID OF SURVEYOR HALFWAY THRO???
names(MergeSurvey)
MergeSurvey$Timothy<-NULL
MergeSurvey$SmoothVetch<-NULL
MergeSurvey$Aster299<-NULL
MergeSurvey$Dicot16<-NULL
MergeSurvey$Dicot19<-NULL
MergeSurvey$Dicot23<-NULL
MergeSurvey$Dicot272<-NULL
MergeSurvey$Dicot34<-NULL
MergeSurvey$Dicot436<-NULL
MergeSurvey$Dicot531<-NULL
MergeSurvey$Dicot11<-NULL
MergeSurvey$Dicot17<-NULL
MergeSurvey$Dicot2<-NULL
MergeSurvey$Dicot248<-NULL
MergeSurvey$Dicot29<-NULL
MergeSurvey$Aster424<-NULL
MergeSurvey$Aster446<-NULL
MergeSurvey$Aster491<-NULL
MergeSurvey$Dicot36<-NULL
MergeSurvey$Dicot47<-NULL
MergeSurvey$Dicot7<-NULL
MergeSurvey$Dicot14<-NULL
MergeSurvey$Dicot179<-NULL
MergeSurvey$Dicot20<-NULL
MergeSurvey$Dicot25<-NULL
MergeSurvey$Dicot3<-NULL
MergeSurvey$Dicot4<-NULL
MergeSurvey$Dicot5<-NULL
MergeSurvey$Dicot75<-NULL
MergeSurvey$Dicot15<-NULL
MergeSurvey$Dicot18<-NULL
MergeSurvey$Dicot21<-NULL
MergeSurvey$Dicot26<-NULL
MergeSurvey$Dicot31<-NULL
MergeSurvey$Dicot428<-NULL
MergeSurvey$Dicot50<-NULL
MergeSurvey$Dicot8<-NULL
MergeSurvey$Dicot9<-NULL
MergeSurvey$Grass173<-NULL
MergeSurvey$Grass451<-NULL
MergeSurvey$Grass7<-NULL
MergeSurvey$Grass191<-NULL
MergeSurvey$Grass461<-NULL
MergeSurvey$Grass72<-NULL
MergeSurvey$Grass199<-NULL
MergeSurvey$Grass485<-NULL
MergeSurvey$Grass87<-NULL
MergeSurvey$Grass406<-NULL
MergeSurvey$Grass524<-NULL
MergeSurvey$Sedge27<-NULL
MergeSurvey$Sedge290<-NULL
MergeSurvey$Sedge321<-NULL
MergeSurvey$Sedge402<-NULL
MergeSurvey$Sedge519<-NULL
MergeSurvey$Shrub22<-NULL
MergeSurvey$Grasssp1<-NULL
MergeSurvey$Grasssp2<-NULL
MergeSurvey$Grasssp3<-NULL
MergeSurvey$s1<-NULL
MergeSurvey$s2<-NULL
MergeSurvey$s3<-NULL
MergeSurvey$seedlingsp1<-NULL
MergeSurvey$seedlingsp8<-NULL
MergeSurvey$seedlingsp12<-NULL
MergeSurvey$seedlingsp20<-NULL
MergeSurvey$seedlingsp26<-NULL
MergeSurvey$seedlingsp27<-NULL
MergeSurvey$seedlingsp9<-NULL
MergeSurvey$woodyplantsp1<-NULL
MergeSurvey$Bromussp<-NULL
MergeSurvey$solidagosp3<-NULL
MergeSurvey$Symphyotrichumsp<-NULL
MergeSurvey$Hawthorn1<-NULL
MergeSurvey$Goldenrod1<-NULL
MergeSurvey$Darkgreenseedling<-NULL
MergeSurvey$dominate_sp_1<-NULL
MergeSurvey$dominate_sp_2<-NULL
#MergeSurvey$Surveyor<-NULL
MergeSurvey$propwoodyrichness<-NULL
MergeSurvey$richness<-NULL
MergeSurvey$woodyrichness<-NULL
MergeSurvey$date<-NULL
View(MergeSurvey)
names(MergeSurvey)
#get rid of NAs problem???? why does this get rid of NA/0s?
#none of these work so far
#CleanMergeSurvey<-MergeSurvey[is.na(MergeSurvey)]<-0
#CleanMergeSurvey<-lapply(MergeSurvey, function(col) {replace(col, is.na(col), 0)})
####original
#CleanMergeSurvey<-MergeSurvey[,colSums(is.na(MergeSurvey))==0]
#MergeSurvey[is.na(MergeSurvey)]<-0
#CleanMergeSurvey <- replace(MergeSurvey, is.na(MergeSurvey), 0)
#View(CleanMergeSurvey)
#names(CleanMergeSurvey)
#summary(CleanMergeSurvey)
#
#hard to get rid of these???????
rowSums(MergeSurvey[ ,c(4:131,133:153)]!=0) #a couple lots with only 1 species
MergeSurveyPres<-MergeSurvey[which((rowSums(MergeSurvey[,c(4:131,133:153)]!=0)>2)),] #need to have at least 1 species in the plot
names(MergeSurveyPres)
rowSums(MergeSurveyPres[ ,c(4:131,133:153)]!=0) #a couple lots with only 1 species
#??????? same number
#Merge.env<-MergeSurveyPres[,c(1:2,153)]
#Merge.matrix<-MergeSurvey[,c(3:152)]
#names(Merge.matrix)
#### to swith pres abscomm.pa <- decostand(comm_merged, method = "pa")
#site by surveyor
#Merge.env$Group <- with(Merge.env, interaction(Surveyor,Location, sep = ": "))
#RENAME groups
#Merge.env$Group <- gsub("Jones_Cleveland Trust (2012)","Cleveland Trust (2012):Jones",Merge.env$Group)
#Merge.env$Group <- gsub("Jones_Dover (2001)","Dover (2001):Jones",Merge.env$Group)
#Merge.env$Group <- gsub("Jones_Hines Hill (1991)","Hines Hill (1991):Jones",Merge.env$Group)
#Merge.env$Group <- gsub("Jones_Rockside Road (1984)","Rockside Road (1984):Jones",Merge.env$Group)
#Merge.env$Group <- gsub("Jones_Snowville (1999)","Snowville (1999):Jones",Merge.env$Group)
#Merge.env$Group <- gsub("Ruggles_Cleveland Trust (2012)","Cleveland Trust (2012):Ruggles",Merge.env$Group)
#Merge.env$Group <- gsub("Ruggles_Dover (2001)","Dover (2001):Ruggles",Merge.env$Group)
#Merge.env$Group <- gsub("Ruggles_Hines Hill (1991)","Hines Hill (1991):Ruggles",Merge.env$Group)
#Merge.env$Group <- gsub("Ruggles_Rockside Road (1984)","Rockside Road (1984):Ruggles",Merge.env$Group)
###need to finish above, NOT WORKING???






########2 OUTLIERS AT CT
#
#jones and ruggles NMDS
#ORIGINAL all points
Merge.ord<-metaMDS(MergeSurveyPres[,c(4:131,133:153)], distance='jaccard') #bray curtis distance col 3-25
Merge.ord
#check out of 341 qand 1 as outliers
CorCol<-MergeSurveyPres[,c(4:131,133:153)]
names(CorCol)
Merge.ord<-metaMDS(CorCol, distance='jaccard') #bray curtis distance col 3-25
CorBoth<-CorCol[c(2:306,308:325),]
Merge.ord<-metaMDS(CorBoth, distance='jaccard') #bray curtis distance col 3-25
Merge.ord
Merge.env<-MergeSurveyPres[c(2:306,308:325),c(1:3,132,154)]
######REPORT STRESS 
Merge.ord$stress
Merge.ord$points
#check out of 341 qand 1 as outliers
which(Merge.ord$points[,1]>1)
plot(Merge.ord)
#get rid of outliers
#text(Merge.ord, display="sites", col="red", pchhttp://127.0.0.1:24110/graphics/plot_zoom_png?width=1186&height=863=1, cex=0.5)
#centroids <- aggregate(scores(Merge.ord)$sites, by = list(Merge.env$Group), FUN = mean)
#centroids
#ok, now to get fancy. The jones NMDS1 axis is showing an a reflection of the ruggles. Let's force it the other direction
Merge.ord$points[,1]<-(-1*Merge.ord$points[,1])
plot(Merge.ord, disp='sites', type="n")
#ordihull(Merge.ord, Merge.env$Surveyor, draw="polygon", col=c("grey75", "white"),label=FALSE)
#legend(x=-2.5,y=1,legend=c("Jones","Ruggles"),bty="n",fill=c("grey75", "white"))
##### made points bigger, ADD MOST COMMON SPECIES!!!!
points(Merge.ord, display="sites", select=which(Merge.env$Location=="Cleveland Trust (2012)"), pch=19, cex=1.1,col="darkblue")
points(Merge.ord, display="sites", select=which(Merge.env$Location=="Dover (2001)"), pch=20, cex=1.2, col="darkorange3")
points(Merge.ord, display="sites", select=which(Merge.env$Location=="Hines Hill (1991)"), pch=21, cex=1.1, col="yellow4")
points(Merge.ord, display="sites", select=which(Merge.env$Location=="Rockside Road (1984)"), pch=22, cex=1.1,col="darkgreen")
points(Merge.ord, display="sites", select=which(Merge.env$Location=="Snowville (1999)"), pch=18, cex=1.1,col="red")
#text(jones.ord, display="species", col="red", pch=1, cex=0.5)
#par(xpd=TRUE)
#legend(x=1.1,y=1,legend=c("Cleveland Trust (2012)","Dover (2001)","Hines Hill (1991)","Rockside Road (1984)","Snowville (1999)"),bty="n",fill=c("darkblue", "darkorange", "yellow3", "darkgreen","darkred"))
GroupColor<-c("Jones: Cleveland Trust (2012)"="darkblue","Ruggles: Cleveland Trust (2012)"="lightblue","Jones: Dover (2001)"="darkorange4","Ruggles: Dover (2001)"="burlywood2","Jones: Hines Hill (1991)"="yellow4","Ruggles: Hines Hill (1991)"="yellow","Jones: Rockside Road (1984)"="darkgreen","Ruggles: Rockside Road (1984)"="lightgreen","Jones: Snowville (1999)"="red")
ordiellipse(Merge.ord, Merge.env$Group, draw="polygon", col=c(GroupColor), kind="se", 
            conf=0.999, label=FALSE)
# legend colors match polygons, alpha order by surv? or by site???
legend(x=.82,y=.95,legend=c("Jones: Cleveland Trust (2012)","Ruggles: Cleveland Trust (2012)","Jones: Dover (2001)","Ruggles: Dover (2001)","Jones: Hines Hill (1991)","Ruggles: Hines Hill (1991)","Jones: Rockside Road (1984)","Ruggles: Rockside Road (1984)","Jones: Snowville (1999)"),bty="n",fill=c("darkblue","lightblue","darkorange4","burlywood2","yellow4","yellow","darkgreen","lightgreen","red"))
#legend(x=1.7,y=1.2,legend=c("Jones_Cleveland Trust (2012)","Jones_Dover (2001)","Jones_Hines Hill (1991)","Jones_Rockside Road (1984)","Jones_Snowville (1999)","Ruggles_Cleveland Trust (2012)","Ruggles_Dover (2001)","Ruggles_Hines Hill (1991)","Ruggles_Rockside Road (1984)"),bty="n",fill=c("darkblue", "darkorange3", "yellow4", "darkgreen","red","lightblue","burlywood2","yellow","lightgreen"))
#"Jones_Cleveland Trust (2012)"="darkblue","Jones_Dover (2001)"="darkorange3","Jones_Hines Hill (1991)"="yellow4","Jones_Rockside Road (1984)"="darkgreen","Jones_Snowville (1999)"="red","Ruggles_Cleveland Trust (2012)"="lightblue","Ruggles_Dover (2001)"="burlywood2","Ruggles_Hines Hill (1991)"="yellow","Ruggles_Rockside Road (1984)"="lightgreen"))
#"Jones_Cleveland Trust (2012)","Jones_Dover (2001)","Jones_Hines Hill (1991)","Jones_Rockside Road (1984)","Jones_Snowville (1999)","Ruggles_Cleveland Trust (2012)","Ruggles_Dover (2001)","Ruggles_Hines Hill (1991)","Ruggles_Rockside Road (1984)"),bty="n",fill=c("darkblue", "darkorange", "yellow3", "darkgreen","darkred"))
####keep text on plot???
#text(centroids$NMDS1, centroids$NMDS2, labels = centroids$Group.1, 
#   cex = 0.8, font = 2, pos = 3)
#"darkblue","darkorange3","yellow4","darkgreen","red","yellow","lightgreen","lightblue","burlywood2"
#####NAME LABELS/order ALL MESSED UP STILL...... WORKS NOW!!!!!
#?dblue,JHH,JD,x,x,x,x,JCT,x
#check order ASSIGN COLORS BASED ON? ADD LINE
#str(ordiellipse(Merge.ord, Merge.env$Group, draw="polygon", col=c("darkblue","darkorange3","yellow4","darkgreen","red","yellow","lightgreen","lightblue","burlywood2"), kind="se", 
# conf=0.999, label=FALSE))

#permanova difference between years? some sites shifted more than others? perdisp dispersion test?
#readd merge.env
#Merge.All$Group <- with(CleanMergeSurvey, interaction(Surveyor,Location, sep = "_"))
### use jaccard or other???
#clean merge survey and add groupede col? STILL EMPTY ROW????
#CleanMergeSurvey$Group <- with(CleanMergeSurvey, interaction(Surveyor,Location, sep = ": "))
#d.manova <- adonis2(CleanMergeSurvey[,3:33] ~ CleanMergeSurvey$Group, method = "jaccard", data= CleanMergeSurvey)
#d.manova
#MergeSurveyPres$Group <- with(MergeSurveyPres, interaction(Surveyor,Location, sep = ": "))

# OUTLIERS STILL IN DONT USE....
#by group both location/surveyor  SIG!! 0.001
#d.manova <- adonis2(MergeSurveyPres[,c(3:131,133:152)] ~ MergeSurveyPres$Group, method = "jaccard", data= MergeSurveyPres)
#d.manova
#tukey?????
#TukeyHSD(d.manova)

#by LOCATION both location, SURVEYOR COL EXCLUDED SIG 0.001!!
#Loc.manova <- adonis2(MergeSurveyPres[,c(3:131,133:152)] ~ MergeSurveyPres$Location, method = "jaccard", data= MergeSurveyPres)
#Loc.manova
#ADD NMDS

#by SURVEYOR both surveyor, surveyor col excluded, SIG 0.001!!
#Sur.manova <- adonis2(MergeSurveyPres[,c(3:131,133:152)] ~ MergeSurveyPres$Surveyor, method = "jaccard", data= MergeSurveyPres)
#Sur.manova
#ADD NMDS

#interaction btn both loc and survey, did it work??? or jsut the same as group?
#LocSur.manova <- adonis2(MergeSurveyPres[,c(3:131,133:152)] ~ MergeSurveyPres$Location*MergeSurveyPres$Surveyor, method = "jaccard", data= MergeSurveyPres)
#LocSur.manova
#### no doesnt work
#TukeyHSD(LocSur.manova)


#SWITCH OUT WITH OUTLIERS REMOVED???
#by group both location/surveyor  SIG!! 0.001
Grp.manova <- adonis2(CorBoth ~ Merge.env$Group, method = "jaccard", data= CorBoth)
Grp.manova
#tukey?????
#TukeyHSD(d.manova)

#by LOCATION both location, SURVEYOR COL EXCLUDED SIG 0.001!!
Loc.manova <- adonis2(CorBoth ~ Merge.env$Location, method = "jaccard", data= MergeSurveyPres)
Loc.manova

#by compaction  SIG!! 0.001
Comp.manova <- adonis2(CorBoth ~ Merge.env$CompactionStatus, method = "jaccard", data= CorBoth)
Comp.manova

#by compaction and surveyor/year  SIG!! 0.001
SurComp.manova <- adonis2(CorBoth ~ Merge.env$CompactionStatus*Merge.env$Surveyor, method = "jaccard", data= CorBoth)
SurComp.manova

# DONT HAVE THAT SEPARATE by SURVEYOR both surveyor, surveyor col excluded, SIG 0.001!!
#Sur.manova <- adonis2(MergeSurveyPres[,c(3:131,133:152)] ~ MergeSurveyPres$Surveyor, method = "jaccard", data= MergeSurveyPres)
Sur.manova <- adonis2(CorBoth ~ Merge.env$Surveyor, method = "jaccard", data= CorBoth)
Sur.manova

#interaction btn both loc and survey, did it work??? or jsut the same as group?
#LocSur.manova <- adonis2(MergeSurveyPres[,c(3:131,133:152)] ~ MergeSurveyPres$Location*MergeSurveyPres$Surveyor, method = "jaccard", data= MergeSurveyPres)
LocSur.manova <- adonis2(CorBoth ~ Merge.env$Location*Merge.env$Surveyor, method = "jaccard", data= CorBoth)
LocSur.manova
#### no doesnt work? why not pull out interaction sep?
#TukeyHSD(LocSur.manova)

# Species Richness
####which dataset to use? figure out col names, find nonnumeric ones, how to find nonnumeric #?
#names(CleanMergeSurvey)
######error group_by??
#CombRichness<-CleanMergeSurvey%>%mutate(Abundance=rowSums(.[,5:236]))%>%
# group_by(Plot)%>%
#summarise_all(sum)
#CombRichness
#View(CombRichness)
#CombRichness$Richness<-apply(CombRichness[,3:33]>0,1,sum)

#WORKING!!!!
#names(CorBoth)
CombRichness<-CorBoth%>%mutate(Abundance=rowSums(.[,]))%>%
  group_by(Merge.env$Plot,Merge.env$Location,Merge.env$Group,Merge.env$CompactionStatus,Merge.env$Surveyor)%>%
  summarise_all(sum)
colnames(CombRichness)
#rename col names
names(CombRichness)<-gsub("Merge.env.Plot","Plot",names(CombRichness))
names(CombRichness)<-gsub("Merge.env.Location","Location",names(CombRichness))
names(CombRichness)<-gsub("Merge.env.Group","Group",names(CombRichness))
names(CombRichness)<-gsub("Merge.env.CompactionStatus","CompactionStatus",names(CombRichness))
names(CombRichness)<-gsub("Merge.env.Surveyor","Surveyor",names(CombRichness))
#View(CombRichness)
#only plot and abundance
SpRichness<-CombRichness[,c(1:5,155)]
#View(SpRichness)
## base plot, sp richness by location only
#### NOT IN CORRECT AGE ORDER/levels no working???
# not needed level<-c('Control','Forest ECM Mix','Pin Oak','Mine','Forest ECM Mix + Mine','Pin Oak + Mine')
# not needed SpRichmeans<-tapply(SpRichness$Abundance,as.factor(SpRichness$`Merge.env$Group`),mean)
##### ADD LEVELS AND DECIDE COLORS TO FINAL
SpRichnessLocplot <- ggplot(SpRichness,aes(x=factor(SpRichness$`Location`,level=c("Cleveland Trust (2012)","Dover (2001)","Snowville (1999)","Hines Hill (1991)","Rockside Road (1984)")),y=SpRichness$Abundance,fill=factor(SpRichness$`Surveyor`,level=c("Ruggles","Jones"))))+
  geom_violin(position=position_dodge(0.9))+
  geom_boxplot(width=0.1,position=position_dodge(0.9))+
  #ylim(0,18)+
  ##scale_y_continuous(breaks=seq(7.3,8.4,by=0.2),limits=c(7.3,8.4))+
  geom_point(position=position_jitter(seed=1,width=0.42),size=0.5)+
  geom_jitter(width=0.18,size=0.5)+
  stat_summary(
    geom = "point",
    fun = "mean",
    aes(group=factor(SpRichness$Surveyor,level=c("Ruggles","Jones"))),
    position=position_dodge(0.9),
    col = "black",
    size = 3,
    shape = 24,
    fill = "red")+
  scale_fill_manual(name="",values=c("springgreen","springgreen4"))+
  theme_bw()+
  theme(axis.text.x = element_text(angle=45, vjust=1, hjust=1))+
  theme(legend.position = "bottom",axis.text.x = element_text(size=14),axis.title.x = element_text(size=14),axis.text.y = element_text(size=14),axis.title.y = element_text(size=14),legend.text = element_text(size=14),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank())+
  labs(title="",x="Site (Year Mining Ceased)",y="Plant Species Abundance")+
  #add title to fill legend, change size?
  guides(fill=guide_legend(title="Surveyor"))+
  geom_vline(xintercept=(1:5)+0.5)
#issue with mean points???
#geom_point(data=SpRichmeans,col='red',pch=18,cex=1.5)
#theme (plot.title = element_text(hjust=0.5))+
SpRichnessLocplot

# location*year=group anova  VERY SIG  2.2e-16***
SpRichGrp <- lm(SpRichness$Abundance~SpRichness$`Group`,data=SpRichness)
## NO BLOCK FACOR?? +as.factor(AmendExp$`Block`)
SpRichGrpaov <- anova(SpRichGrp)
SpRichGrpaov
summary(SpRichGrpaov)
TukeyHSD(aov(SpRichGrp))

# location*year interaction anova  loc and sur alone VERY SIG  2.e-10 & 16***, interaction almost sig  0.05088 
SpRichLocSur <- lm(SpRichness$Abundance~SpRichness$`Location`*SpRichness$Surveyor,data=SpRichness)
## NO BLOCK FACOR?? +as.factor(AmendExp$`Block`)
SpRichLocSuraov <- anova(SpRichLocSur)
SpRichLocSuraov
summary(SpRichLocSuraov)
TukeyHSD(aov(SpRichLocSur))

# surveyor/time only  VERY SIG  2.2e-16***
SpRichSur <- lm(SpRichness$Abundance~SpRichness$`Surveyor`,data=SpRichness)
## NO BLOCK FACOR?? +as.factor(AmendExp$`Block`)
SpRichSuraov <- anova(SpRichSur)
SpRichSuraov
summary(SpRichSuraov)
TukeyHSD(aov(SpRichSur))

# location only  VERY SIG  2.6e-08***
SpRichLoc <- lm(SpRichness$Abundance~SpRichness$`Location`,data=SpRichness)
## NO BLOCK FACOR?? +as.factor(AmendExp$`Block`)
SpRichLocaov <- anova(SpRichLoc)
SpRichLocaov
summary(SpRichLocaov)
TukeyHSD(aov(SpRichLoc))

# compaction status interact with loc WHY NOT WORKING?
SpRichCompLoc <- lm(SpRichness$Abundance~SpRichness$`CompactionStatus`*SpRichness$Location,data=SpRichness)
## NO BLOCK FACOR?? +as.factor(AmendExp$`Block`)
SpRichCompLocaov <- anova(SpRichCompLoc)
SpRichCompLocaov
summary(SpRichCompLocaov)
TukeyHSD(aov(SpRichCompLoc))

# compaction status only  VERY SIG  4.11e-13 ***
SpRichComp <- lm(SpRichness$Abundance~SpRichness$`CompactionStatus`,data=SpRichness)
## NO BLOCK FACOR?? +as.factor(AmendExp$`Block`)
SpRichCompaov <- anova(SpRichComp)
SpRichCompaov
summary(SpRichCompaov)
TukeyHSD(aov(SpRichComp))

SpRichnessCompplot <- ggplot(SpRichness,aes(x=factor(SpRichness$`CompactionStatus`),y=SpRichness$Abundance,fill=factor(SpRichness$`Surveyor`,level=c("Ruggles","Jones"))))+
  geom_violin(position=position_dodge(0.9))+
  geom_boxplot(width=0.1,position=position_dodge(0.9))+
  geom_point(position=position_jitter(seed=1,width=0.42),size=0.5)+
  geom_jitter(width=0.18,size=0.5)+
  stat_summary(
    geom = "point",
    fun = "mean",
    aes(group=factor(SpRichness$Surveyor,level=c("Ruggles","Jones"))),
    position=position_dodge(0.9),
    col = "black",
    size = 3,
    shape = 24,
    fill = "red")+
  ##scale_fill_manual(name="",values=c("tomato","orange","lightblue","lightgreen"))+
  theme_bw()+
  theme(axis.text.x = element_text(angle=45, vjust=1, hjust=1))+
  theme(legend.position = "bottom",axis.text.x = element_text(size=14),axis.title.x = element_text(size=14),axis.text.y = element_text(size=14),axis.title.y = element_text(size=14),legend.text = element_text(size=14),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank())+
  labs(title="",x="Site (Year Mining Ceased)",y="Plant Species Abundance")+
  guides(fill=guide_legend(title="Site (Year Mining Ceased)"))+
  geom_vline(xintercept=(1:2)+0.5)

SpRichnessCompplot

# compaction status+surveyor interaction  VERY SIG  4.11e-13 ***
####WHY NO INTERACTION?
SpRichCompSur <- lm(SpRichness$Abundance~SpRichness$CompactionStatus*SpRichness$Surveyor,data=SpRichness)
## NO BLOCK FACOR?? +as.factor(AmendExp$`Block`)
SpRichCompSuraov <- anova(SpRichCompSur)
SpRichCompSuraov
summary(SpRichCompSuraov)
TukeyHSD(aov(SpRichCompSur))

# compaction status+surveyor+location interaction ALL SIG * OR VERY SIG  ***
####WHY NO INTERACTION?
SpRichCompSurLoc <- lm(SpRichness$Abundance~SpRichness$CompactionStatus*SpRichness$Surveyor*SpRichness$Location,data=SpRichness)
## NO BLOCK FACOR?? +as.factor(AmendExp$`Block`)
SpRichCompSurLocaov <- anova(SpRichCompSurLoc)
SpRichCompSurLocaov
summary(SpRichCompSurLocaov)
TukeyHSD(aov(SpRichCompSurLoc))

#sp richness by group, compact status, age, time/collector
### NEED TO ADD these variables somehow

####WOODY SPECIES
#create woody sp abundance ds
WoodyRichness<-subset(CombRichness, select = c("Plot","Location","Group","CompactionStatus","Surveyor","Ashseedling","AutumnOlive", "BlackRaspberry", "Blackberrysp1","Elmseedling","GlossyBuckthorn","GrayDogwood","JapaneseHoneysuckle","Mapleseedling","MultifloraRose","Oak1","PoisonIvy","SandbarWillow","Sycamoreseedling","TulipTreeseedling","Virginiacreeper","Populustremuloides"))
WoodyAbun<-WoodyRichness[,c(6:22)]
# calculate woody sp abundance
WoodyRichnessCal<-WoodyAbun%>%mutate(Abundance=rowSums(.[,]))%>%
  group_by(WoodyRichness$`Plot`,WoodyRichness$`Location`,WoodyRichness$`Group`,WoodyRichness$`CompactionStatus`,WoodyRichness$`Surveyor`)%>%
  summarise_all(sum)
#only plot and abundance
WoodySpRichness<-WoodyRichnessCal[,c(1:5,23)]
#change col names
names(WoodySpRichness)<-gsub("WoodyRichness.Plot","Plot",names(WoodySpRichness))
names(WoodySpRichness)<-gsub("WoodyRichness.Location","Location",names(WoodySpRichness))
names(WoodySpRichness)<-gsub("WoodyRichness.Group","Group",names(WoodySpRichness))
names(WoodySpRichness)<-gsub("WoodyRichness.CompactionStatus","CompactionStatus",names(WoodySpRichness))
names(WoodySpRichness)<-gsub("WoodyRichness.Surveyor","Surveyor",names(WoodySpRichness))
#figure out why negative, fixed needto jitter positive only
#which(WoodyRichness[,c(6:22)]<=0)

# surveyor/time only NOT SIG
WoodySpRichSur <- lm(WoodySpRichness$Abundance~WoodySpRichness$`Surveyor`,data=WoodySpRichness)
## NO BLOCK FACOR?? +as.factor(AmendExp$`Block`)
WoodySpRichSuraov <- anova(WoodySpRichSur)
WoodySpRichSuraov
summary(WoodySpRichSuraov)
TukeyHSD(aov(WoodySpRichSur))

# location ONLY VERY SIG ***
WoodySpRichLoc <- lm(WoodySpRichness$Abundance~WoodySpRichness$`Location`,data=WoodySpRichness)
## NO BLOCK FACOR?? +as.factor(AmendExp$`Block`)
WoodySpRichLocaov <- anova(WoodySpRichLoc)
WoodySpRichLocaov
summary(WoodySpRichLocaov)
TukeyHSD(aov(WoodySpRichLoc))

##### ADD LEVELS AND DECIDE COLORS TO FINAL
WoodySpRichnessLocplot <- ggplot(WoodySpRichness,aes(x=factor(WoodySpRichness$`Location`,level=c("Cleveland Trust (2012)","Dover (2001)","Snowville (1999)","Hines Hill (1991)","Rockside Road (1984)")),y=WoodySpRichness$Abundance,fill=factor(WoodySpRichness$`CompactionStatus`,level=c("Unripped","Ripped"))))+
  geom_violin(position=position_dodge(0.9))+
  geom_boxplot(width=0.1,position=position_dodge(0.9))+
  ##scale_y_continuous(breaks=seq(7.3,8.4,by=0.2),limits=c(7.3,8.4))+
  geom_point(position=position_jitter(seed=1,width=0.42),size=0.5)+
  geom_jitter(width=0.1,size=0.5)+
  scale_y_continuous(breaks=c(0,1,2,3),limits = c(0, 3), oob = scales::squish)+
  stat_summary(
    geom = "point",
    fun = "mean",
    aes(group=factor(WoodySpRichness$CompactionStatus,level=c("Unripped","Ripped"))),
    position=position_dodge(0.9),
    col = "black",
    size = 3,
    shape = 24,
    fill = "red")+
  ##scale_fill_manual(name="",values=c("tomato","orange","lightblue","lightgreen"))+
  theme_bw()+
  theme(axis.text.x = element_text(angle=45, vjust=1, hjust=1))+
  theme(legend.position = "bottom",axis.text.x = element_text(size=14),axis.title.x = element_text(size=14),axis.text.y = element_text(size=14),axis.title.y = element_text(size=14),legend.text = element_text(size=14),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank())+
  labs(title="",x="Site (Year Mining Ceased)",y="Woody Plant Species Abundance")+
  #add title to fill legend, change size?
  guides(fill=guide_legend(title="Compaction Status"))+
  geom_vline(xintercept=(1:4)+0.5)
#theme (plot.title = element_text(hjust=0.5))+
WoodySpRichnessLocplot

WoodySpRichnessLocSurplot <- ggplot(WoodySpRichness,aes(x=factor(WoodySpRichness$`Location`,level=c("Cleveland Trust (2012)","Dover (2001)","Snowville (1999)","Hines Hill (1991)","Rockside Road (1984)")),y=WoodySpRichness$Abundance,fill=factor(WoodySpRichness$Surveyor,level=c("Ruggles","Jones"))))+
  geom_violin(position=position_dodge(0.9))+
  geom_boxplot(width=0.1,position=position_dodge(0.9))+
  ##scale_y_continuous(breaks=seq(7.3,8.4,by=0.2),limits=c(7.3,8.4))+
  geom_point(position=position_jitter(seed=1,width=0.42),size=0.5)+
  geom_jitter(width=0.1,size=0.5)+
  scale_y_continuous(breaks=c(0,1,2,3),limits = c(0, 3), oob = scales::squish)+
  stat_summary(
    geom = "point",
    fun = "mean",
    aes(group=factor(WoodySpRichness$Surveyor,level=c("Ruggles","Jones"))),
    position=position_dodge(0.9),
    col = "black",
    size = 3,
    shape = 24,
    fill = "red")+
  scale_fill_manual(name="",values=c("springgreen","springgreen4"))+
  theme_bw()+
  theme(axis.text.x = element_text(angle=45, vjust=1, hjust=1))+
  theme(legend.position = "bottom",axis.text.x = element_text(size=14),axis.title.x = element_text(size=14),axis.text.y = element_text(size=14),axis.title.y = element_text(size=14),legend.text = element_text(size=14),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank())+
  labs(title="",x="Site (Year Mining Ceased)",y="Woody Plant Species Abundance")+
  #add title to fill legend, change size?
  guides(fill=guide_legend(title="Surveyor"))+
  geom_vline(xintercept=(1:4)+0.5)
#theme (plot.title = element_text(hjust=0.5))+
WoodySpRichnessLocSurplot

# group both time/location VERY SIG ***
WoodySpRichGrp <- lm(WoodySpRichness$Abundance~WoodySpRichness$`Group`,data=WoodySpRichness)
## NO BLOCK FACOR?? +as.factor(AmendExp$`Block`)
WoodySpRichGrpaov <- anova(WoodySpRichGrp)
WoodySpRichGrpaov
summary(WoodySpRichGrpaov)
TukeyHSD(aov(WoodySpRichGrp))

# time/location interaction sep SOME VERY SIG ***
WoodySpRichLocSur <- lm(WoodySpRichness$Abundance~WoodySpRichness$`Location`*WoodySpRichness$`Surveyor`,data=WoodySpRichness)
## NO BLOCK FACOR?? +as.factor(AmendExp$`Block`)
WoodySpRichLocSuraov <- anova(WoodySpRichLocSur)
WoodySpRichLocSuraov
summary(WoodySpRichLocSuraov)
TukeyHSD(aov(WoodySpRichLocSur))

# compaction status NOT SIG  0.08
WoodySpRichComp <- lm(WoodySpRichness$Abundance~WoodySpRichness$`CompactionStatus`,data=WoodySpRichness)
## NO BLOCK FACOR?? +as.factor(AmendExp$`Block`)
WoodySpRichCompaov <- anova(WoodySpRichComp)
WoodySpRichCompaov
summary(WoodySpRichCompaov)
TukeyHSD(aov(WoodySpRichComp))

# surveyor compaction interaction sep SOME VERY SIG ***
#### WHY NOT SHOWING INTERACTION??
WoodySpRichCompSur <- lm(WoodySpRichness$Abundance~WoodySpRichness$CompactionStatus*WoodySpRichness$Surveyor,data=WoodySpRichness)
## NO BLOCK FACOR?? +as.factor(AmendExp$`Block`)
WoodySpRichCompSuraov <- anova(WoodySpRichCompSur)
WoodySpRichCompSuraov
summary(WoodySpRichCompSuraov)
TukeyHSD(aov(WoodySpRichCompSur))

####INVASIVE SPECIES only 
#create INVASIVE sp abundance ds
#### add nonnative sp???
#names(InvRichness)
InvRichness<-subset(CombRichness, select = c("Plot","Location","Group","CompactionStatus","Surveyor","AutumnOlive", "ChineseSilvergrass", 
                                             "CommonReedGrass","ErectHedgeparsley","GarlicMustard","GlossyBuckthorn","Mugwort","JapaneseHoneysuckle","MultifloraRose",
                                             "ReedCanaryGrass","SmoothBromegrass","VelvetGrass","WildTeasel","Lythrumsalicaria"))
InvAbun<-InvRichness[,c(6:19)]
# calculate woody sp abundance
InvRichnessCal<-InvAbun%>%mutate(Abundance=rowSums(.[,]))%>%
  group_by(InvRichness$`Plot`,InvRichness$`Location`,InvRichness$`Group`,InvRichness$`CompactionStatus`,InvRichness$`Surveyor`)%>%
  summarise_all(sum)
#only plot and abundance
InvSpRichness<-InvRichnessCal[,c(1:5,20)]
#change names
names(InvSpRichness)<-gsub("InvRichness.Plot","Plot",names(InvSpRichness))
names(InvSpRichness)<-gsub("InvRichness.Location","Location",names(InvSpRichness))
names(InvSpRichness)<-gsub("InvRichness.Group","Group",names(InvSpRichness))
names(InvSpRichness)<-gsub("InvRichness.CompactionStatus","CompactionStatus",names(InvSpRichness))
names(InvSpRichness)<-gsub("InvRichness.Surveyor","Surveyor",names(InvSpRichness))

# surveyor/time only NOT SIG 0.9
InvSpRichSur <- lm(InvSpRichness$Abundance~InvSpRichness$`Surveyor`,data=InvSpRichness)
## NO BLOCK FACOR?? +as.factor(AmendExp$`Block`)
InvSpRichSuraov <- anova(InvSpRichSur)
InvSpRichSuraov
summary(InvSpRichSuraov)
TukeyHSD(aov(InvSpRichSur))

# location ONLY VERY SIG ***
InvSpRichLoc <- lm(InvSpRichness$Abundance~InvSpRichness$`Location`,data=InvSpRichness)
## NO BLOCK FACOR?? +as.factor(AmendExp$`Block`)
InvSpRichLocaov <- anova(InvSpRichLoc)
InvSpRichLocaov
summary(InvSpRichLocaov)
TukeyHSD(aov(InvSpRichLoc))

# WHY r THERE NEG #? TOO many 0s? fixed!
InvSpRichnessLocplot <- ggplot(InvSpRichness,aes(x=factor(InvSpRichness$`Location`,level=c("Cleveland Trust (2012)","Dover (2001)","Snowville (1999)","Hines Hill (1991)","Rockside Road (1984)")),y=InvSpRichness$Abundance,fill=factor(InvSpRichness$`CompactionStatus`,level=c("Unripped","Ripped"))))+
  geom_violin(position=position_dodge(0.9))+
  geom_boxplot(width=0.1,position=position_dodge(0.9))+
  #ylim(0,3)+
  geom_point(position=position_jitter(seed=1,width=0.42),size=0.5)+
  geom_jitter(width=0.18,size=0.5)+
  #make sure points jitter above 0
  scale_y_continuous(breaks=c(0,1,2),limits = c(0, 2), oob = scales::squish)+
  #scale_y_continuous(breaks=seq(0,1,2),limits=c(0,2))+
  stat_summary(
    geom = "point",
    fun = "mean",
    aes(group=factor(InvSpRichness$CompactionStatus,level=c("Unripped","Ripped"))),
    position=position_dodge(0.9),
    col = "black",
    size = 3,
    shape = 24,
    fill = "red")+
  ##scale_fill_manual(name="",values=c("tomato","orange","lightblue","lightgreen"))+
  theme_bw()+
  theme(axis.text.x = element_text(angle=45, vjust=1, hjust=1))+
  theme(legend.position = "bottom",axis.text.x = element_text(size=14),axis.title.x = element_text(size=14),axis.text.y = element_text(size=14),axis.title.y = element_text(size=14),legend.text = element_text(size=14),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank())+
  labs(title="",x="Site (Year Mining Ceased)",y="Invasive Plant Species Abundance")+
  #add title to fill legend, change size?
  guides(fill=guide_legend(title="Compaction Status"))+
  geom_vline(xintercept=(1:4)+0.5)
#theme (plot.title = element_text(hjust=0.5))+
InvSpRichnessLocplot

# loc with surv
InvSpRichnessLocSurplot <- ggplot(InvSpRichness,aes(x=factor(InvSpRichness$`Location`,level=c("Cleveland Trust (2012)","Dover (2001)","Snowville (1999)","Hines Hill (1991)","Rockside Road (1984)")),y=InvSpRichness$Abundance,fill=factor(InvSpRichness$`Surveyor`,level=c("Ruggles","Jones"))))+
  geom_violin(position=position_dodge(0.9))+
  geom_boxplot(width=0.1,position=position_dodge(0.9))+
  #ylim(0,3)+
  geom_point(position=position_jitter(seed=1,width=0.42),size=0.5)+
  geom_jitter(width=0.18,size=0.5)+
  #make sure points jitter above 0
  scale_y_continuous(breaks=c(0,1,2),limits = c(0, 2), oob = scales::squish)+
  #scale_y_continuous(breaks=seq(0,1,2),limits=c(0,2))+
  stat_summary(
    geom = "point",
    fun = "mean",
    aes(group=factor(InvSpRichness$Surveyor,level=c("Ruggles","Jones"))),
    position=position_dodge(0.9),
    col = "black",
    size = 3,
    shape = 24,
    fill = "red")+
  ##scale_fill_manual(name="",values=c("tomato","orange","lightblue","lightgreen"))+
  theme_bw()+
  theme(axis.text.x = element_text(angle=45, vjust=1, hjust=1))+
  theme(legend.position = "bottom",axis.text.x = element_text(size=14),axis.title.x = element_text(size=14),axis.text.y = element_text(size=14),axis.title.y = element_text(size=14),legend.text = element_text(size=14),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank())+
  labs(title="",x="Site (Year Mining Ceased)",y="Invasive Plant Species Abundance")+
  #add title to fill legend, change size?
  guides(fill=guide_legend(title="Surveyor"))+
  geom_vline(xintercept=(1:4)+0.5)
#theme (plot.title = element_text(hjust=0.5))+
InvSpRichnessLocSurplot

# surveyor/location GROUP very SIG ***
InvSpRichGrp <- lm(InvSpRichness$Abundance~InvSpRichness$`Group`,data=InvSpRichness)
## NO BLOCK FACOR?? +as.factor(AmendExp$`Block`)
InvSpRichGrpaov <- anova(InvSpRichGrp)
InvSpRichGrpaov
summary(InvSpRichGrpaov)
TukeyHSD(aov(InvSpRichGrp))

# surveyor/location INTERACTION slight SIG 0.04
InvSpRichLocSur <- lm(InvSpRichness$Abundance~InvSpRichness$`Surveyor`*InvSpRichness$Location,data=InvSpRichness)
## NO BLOCK FACOR?? +as.factor(AmendExp$`Block`)
InvSpRichLocSuraov <- anova(InvSpRichLocSur)
InvSpRichLocSuraov
summary(InvSpRichLocSuraov)
TukeyHSD(aov(InvSpRichLocSur))

# compaction status SIG  0.002 OR NOT 0.392
InvSpRichComp <- lm(InvSpRichness$Abundance~InvSpRichness$`CompactionStatus`,data=InvSpRichness)
## NO BLOCK FACOR?? +as.factor(AmendExp$`Block`)
InvSpRichCompaov <- anova(InvSpRichComp)
InvSpRichCompaov
summary(InvSpRichCompaov)
TukeyHSD(aov(InvSpRichComp))

InvSpRichnessCompplot <- ggplot(InvSpRichness,aes(x=factor(InvSpRichness$`CompactionStatus`),y=InvSpRichness$Abundance,fill=factor(InvSpRichness$`Surveyor`,level=c("Ruggles","Jones"))))+
  geom_violin(position=position_dodge(0.9))+
  geom_boxplot(width=0.1,position=position_dodge(0.9))+
  geom_point(position=position_jitter(seed=1,width=0.42),size=0.5)+
  geom_jitter(width=0.18,size=0.5)+
  scale_y_continuous(breaks=c(0,1,2,3,4),limits = c(0, 4), oob = scales::squish)+
  stat_summary(
    geom = "point",
    fun = "mean",
    aes(group=factor(InvSpRichness$Surveyor,level=c("Ruggles","Jones"))),
    position=position_dodge(0.9),
    col = "black",
    size = 3,
    shape = 24,
    fill = "red")+
  ##scale_fill_manual(name="",values=c("tomato","orange","lightblue","lightgreen"))+
  theme_bw()+
  theme(axis.text.x = element_text(angle=45, vjust=1, hjust=1))+
  theme(legend.position = "bottom",axis.text.x = element_text(size=14),axis.title.x = element_text(size=14),axis.text.y = element_text(size=14),axis.title.y = element_text(size=14),legend.text = element_text(size=14),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank())+
  labs(title="",x="Compaction Status",y="Invasive Plant Species Richness")+
  guides(fill=guide_legend(title="Surveyor"))+
  geom_vline(xintercept=(1:2)+0.5)

InvSpRichnessCompplot

####NONNATIVE & INVASIVE SPECIES
#create INVASIVE sp abundance ds
#names(NonNatRichnessCal)
NonNatRichness<-subset(CombRichness, select = c("Plot","Location","Group","CompactionStatus","Surveyor","AutumnOlive","BirdsfootTrefoil",
                                                "BittersweetNightshade","BlackMedic","BroadleafPlantain","Bugleweed","BullThistle","CanadaThistle","ChineseSilvergrass",
                                                "Cleavers/BirdStar","Coltsfoot","CommonNettle","CommonOat","CommonReedGrass","CommonSpeedwell","CommonStJohnswort",
                                                "Crownvetch","Dandelion","DeptfordPink","EnglishPlantain","ErectHedgeparsley","EuropeanCentaury","FlatstemmedBlueGrass","GarlicMustard",
                                                "GlossyBuckthorn","HairyVetch","HedgeBedstraw","HoaryWillowherb","JapaneseBristleGrass","JapaneseHoneysuckle","KentuckyBluegrass",
                                                "MeadowRyeGrass","Mugwort","MultifloraRose","NarrowleavedCattail","OrchardGrass","OxeyeDaisy","Quackgrass","QueenAnnesLace",
                                                "RedFescue","ReedCanaryGrass","SmoothBromegrass","SoftBromeGrass","SulphurCinquefoil","TallFescue","ThymeleavedSpeedwell",
                                                "TuberousVetchling","VelvetGrass","WhiteClover","WildGarlic","WildTeasel","Digitariaischaemum","Lythrumsalicaria","Setariapumila",
                                                "Verbascumblattaria","Verbascumthapsus"))
NonNatAbun<-NonNatRichness[,c(6:61)]
# calculate woody sp abundance
NonNatRichnessCal<-NonNatAbun%>%mutate(Abundance=rowSums(.[,]))%>%
  group_by(NonNatRichness$`Plot`,NonNatRichness$`Location`,NonNatRichness$`Group`,NonNatRichness$`CompactionStatus`,NonNatRichness$`Surveyor`)%>%
  summarise_all(sum)
#only plot and abundance
NonNatSpRichness<-NonNatRichnessCal[,c(1:5,62)]
#change names
names(NonNatSpRichness)<-gsub("NonNatRichness.Plot","Plot",names(NonNatSpRichness))
names(NonNatSpRichness)<-gsub("NonNatRichness.Location","Location",names(NonNatSpRichness))
names(NonNatSpRichness)<-gsub("NonNatRichness.Group","Group",names(NonNatSpRichness))
names(NonNatSpRichness)<-gsub("NonNatRichness.CompactionStatus","CompactionStatus",names(NonNatSpRichness))
names(NonNatSpRichness)<-gsub("NonNatRichness.Surveyor","Surveyor",names(NonNatSpRichness))


# surveyor/time only SIG 2.2e-16***
NonNatSpRichSur <- lm(NonNatSpRichness$Abundance~NonNatSpRichness$`Surveyor`,data=NonNatSpRichness)
## NO BLOCK FACOR?? +as.factor(AmendExp$`Block`)
NonNatSpRichSuraov <- anova(NonNatSpRichSur)
NonNatSpRichSuraov
summary(NonNatSpRichSuraov)
TukeyHSD(aov(NonNatSpRichSur))

NonNatSpRichnessSurplot <- ggplot(NonNatSpRichness,aes(x=factor(NonNatSpRichness$`Surveyor`),y=NonNatSpRichness$Abundance,fill=factor(NonNatSpRichness$`CompactionStatus`,level=c("Unripped","Ripped"))))+
  geom_violin(position=position_dodge(0.9))+
  geom_boxplot(width=0.1,position=position_dodge(0.9))+
  #ylim(0,3)+
  geom_point(position=position_jitter(seed=1,width=0.42),size=0.5)+
  geom_jitter(width=0.18,size=0.5)+
  #make sure points jitter above 0
  scale_y_continuous(breaks=c(0,1,2,3,4,5,6,7,8,9,10,11,12),limits = c(0, 12), oob = scales::squish)+
  #scale_y_continuous(breaks=seq(0,1,2),limits=c(0,2))+
  stat_summary(
    geom = "point",
    fun = "mean",
    aes(group=factor(NonNatSpRichness$CompactionStatus,level=c("Unripped","Ripped"))),
    position=position_dodge(0.9),
    col = "black",
    size = 3,
    shape = 24,
    fill = "red")+
  ##scale_fill_manual(name="",values=c("tomato","orange","lightblue","lightgreen"))+
  theme_bw()+
  theme(axis.text.x = element_text(angle=45, vjust=1, hjust=1))+
  theme(legend.position = "bottom",axis.text.x = element_text(size=14),axis.title.x = element_text(size=14),axis.text.y = element_text(size=14),axis.title.y = element_text(size=14),legend.text = element_text(size=14),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank())+
  labs(title="",x="Site (Year Mining Ceased)",y="Non-Native Plant Species Abundance")+
  #add title to fill legend, change size?
  guides(fill=guide_legend(title="Compaction Status"))+
  geom_vline(xintercept=(1:2)+0.5)
#theme (plot.title = element_text(hjust=0.5))+
NonNatSpRichnessSurplot

# location ONLY, VERY SIG ***  2.2e-16***
NonNatSpRichLoc <- lm(NonNatSpRichness$Abundance~NonNatSpRichness$`Location`,data=NonNatSpRichness)
## NO BLOCK FACOR?? +as.factor(AmendExp$`Block`)
NonNatSpRichLocaov <- anova(NonNatSpRichLoc)
NonNatSpRichLocaov
summary(NonNatSpRichLocaov)
TukeyHSD(aov(NonNatSpRichLoc))

NonNatSpRichnessLocplot <- ggplot(NonNatSpRichness,aes(x=factor(NonNatSpRichness$`Location`,level=c("Cleveland Trust (2012)","Dover (2001)","Snowville (1999)","Hines Hill (1991)","Rockside Road (1984)")),y=NonNatSpRichness$Abundance,fill=factor(NonNatSpRichness$`CompactionStatus`,level=c("Unripped","Ripped"))))+
  geom_violin(position=position_dodge(0.9))+
  geom_boxplot(width=0.1,position=position_dodge(0.9))+
  #ylim(0,3)+
  geom_point(position=position_jitter(seed=1,width=0.42),size=0.5)+
  geom_jitter(width=0.18,size=0.5)+
  #make sure points jitter above 0
  scale_y_continuous(breaks=c(0,1,2,3,4,5,6,7,8,9,10,11,12),limits = c(0, 12), oob = scales::squish)+
  #scale_y_continuous(breaks=seq(0,1,2),limits=c(0,2))+
  stat_summary(
    geom = "point",
    fun = "mean",
    aes(group=factor(NonNatSpRichness$CompactionStatus,level=c("Unripped","Ripped"))),
    position=position_dodge(0.9),
    col = "black",
    size = 3,
    shape = 24,
    fill = "red")+
  ##scale_fill_manual(name="",values=c("tomato","orange","lightblue","lightgreen"))+
  theme_bw()+
  theme(axis.text.x = element_text(angle=45, vjust=1, hjust=1))+
  theme(legend.position = "bottom",axis.text.x = element_text(size=14),axis.title.x = element_text(size=14),axis.text.y = element_text(size=14),axis.title.y = element_text(size=14),legend.text = element_text(size=14),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank())+
  labs(title="",x="Site (Year Mining Ceased)",y="Non-Native Plant Species Abundance")+
  #add title to fill legend, change size?
  guides(fill=guide_legend(title="Compaction Status"))+
  geom_vline(xintercept=(1:4)+0.5)
#theme (plot.title = element_text(hjust=0.5))+
NonNatSpRichnessLocplot

# surveyor/location GROUP very SIG ***
NonNatSpRichGrp <- lm(NonNatSpRichness$Abundance~NonNatSpRichness$`Group`,data=NonNatSpRichness)
## NO BLOCK FACOR?? +as.factor(AmendExp$`Block`)
NonNatSpRichGrpaov <- anova(NonNatSpRichGrp)
NonNatSpRichGrpaov
summary(NonNatSpRichGrpaov)
TukeyHSD(aov(NonNatSpRichGrp))

# surveyor/location INTERACTION SIG 0.0001234***
NonNatSpRichLocSur <- lm(NonNatSpRichness$Abundance~NonNatSpRichness$`Surveyor`*NonNatSpRichness$Location,data=NonNatSpRichness)
## NO BLOCK FACOR?? +as.factor(AmendExp$`Block`)
NonNatSpRichLocSuraov <- anova(NonNatSpRichLocSur)
NonNatSpRichLocSuraov
summary(NonNatSpRichLocSuraov)
TukeyHSD(aov(NonNatSpRichLocSur))

NonNatSpRichnessLocSurplot <- ggplot(NonNatSpRichness,aes(x=factor(NonNatSpRichness$`Location`,level=c("Cleveland Trust (2012)","Dover (2001)","Snowville (1999)","Hines Hill (1991)","Rockside Road (1984)")),y=NonNatSpRichness$Abundance,fill=factor(NonNatSpRichness$Surveyor,level=c("Ruggles","Jones"))))+
  geom_violin(position=position_dodge(0.9))+
  geom_boxplot(width=0.1,position=position_dodge(0.9))+
  #ylim(0,3)+
  geom_point(position=position_jitter(seed=1,width=0.42),size=0.5)+
  geom_jitter(width=0.18,size=0.5)+
  #make sure points jitter above 0
  scale_y_continuous(breaks=c(0,1,2,3,4,5,6,7,8,9,10,11,12),limits = c(0, 12), oob = scales::squish)+
  #scale_y_continuous(breaks=seq(0,1,2),limits=c(0,2))+
  stat_summary(
    geom = "point",
    fun = "mean",
    aes(group=factor(NonNatSpRichness$Surveyor,level=c("Ruggles","Jones"))),
    position=position_dodge(0.9),
    col = "black",
    size = 3,
    shape = 24,
    fill = "red")+
  scale_fill_manual(name="",values=c("springgreen","springgreen4"))+
  theme_bw()+
  theme(axis.text.x = element_text(angle=45, vjust=1, hjust=1))+
  theme(legend.position = "bottom",axis.text.x = element_text(size=14),axis.title.x = element_text(size=14),axis.text.y = element_text(size=14),axis.title.y = element_text(size=14),legend.text = element_text(size=14),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank())+
  labs(title="",x="Site (Year Mining Ceased)",y="Non-Native Plant Species Abundance")+
  #add title to fill legend, change size?
  guides(fill=guide_legend(title="Surveyor"))+
  geom_vline(xintercept=(1:4)+0.5)
#theme (plot.title = element_text(hjust=0.5))+
NonNatSpRichnessLocSurplot

# compaction status VERY SIG  2.2E-16***
NonNatSpRichComp <- lm(NonNatSpRichness$Abundance~NonNatSpRichness$`CompactionStatus`,data=NonNatSpRichness)
## NO BLOCK FACOR?? +as.factor(AmendExp$`Block`)
NonNatSpRichCompaov <- anova(NonNatSpRichComp)
NonNatSpRichCompaov
summary(NonNatSpRichCompaov)
TukeyHSD(aov(NonNatSpRichComp))



####NATIVE SPECIES
#create native sp abundance ds
names(NatRichness)
NatRichness<-subset(CombRichness, select = c("Plot","Location","Group","CompactionStatus","Surveyor","AmericanBurnweed","Ashseedling","AwlAmericanAster","BeggersLice","BigBlueStem",
                                             "BlackeyedSusan","BlackMedic","BlackRaspberry","Blackberrysp1","BlueeyedGrass",
                                             "BromeSedge","BroomsedgeBluestem","CalicoAster","CanadaClearweed","CanadaGoldenrod","CockspurHawthorne","CommonFleabane","CrestedSedge",
                                             "EarlyGoldenrod","EasternWoodlandSedge","Elmseedling","FieldHorsetail","FoxRush","GiantGoldenrod","GrassleavedGoldenrod","GrayDogwood",
                                             "GrayGoldenrod","GreensRush","HairyRosettePanicgrass","Healall","HedgeFalseBindweed","HellersRosetteGrass","HoaryTicktrefoil","IndianGrass","IndianHemp","Ironweed","LimestoneMeadowSage","Mapleseedling",          
                                             "NarrowleavedMountainMint","NewEnglandAster","NimblewillMuhly","NoddingBulrush","Oak1","PoisonIvy",
                                             "PovertyGrass","PrairieFleabane","PurpleleafWillowherb","RoadsideAgrimony",
                                             "RoseGentian","RugelsPlantain","SandbarWillow","SlenderRush","SmoothAster",
                                             "SwampThistle","SwansSedge","SweetWoodreed","SwitchGrass","Sycamoreseedling","TallGoldenrod","TallScouringRush","Ticktrefoil",
                                             "TorreysRush","TrueStrawberry","TulipTreeseedling","Virginiacreeper","WhiteVervain","WildBasil",         
                                             "WoolGrass","WrinkleleavedGoldenrod","Yarrow","Populustremuloides","ThreeSeededMecury","BigBluestem",
                                             "PrairieThreeawn","Beggartick","NarrowleafTicktrefoil","Elymusvirginicus","Erigeroncanadensis",     
                                             "Panicumcapillare","Persicarialapathifolia","Polygalaverticillata","Verbenahastata","Wingstem"))
NatAbun<-NatRichness[,c(6:88)]
# calculate woody sp abundance
NatRichnessCal<-NatAbun%>%mutate(Abundance=rowSums(.[,]))%>%
  group_by(NatRichness$`Plot`,NatRichness$`Location`,NatRichness$`Group`,NatRichness$`CompactionStatus`,NatRichness$`Surveyor`)%>%
  summarise_all(sum)
#only plot and abundance
NatSpRichness<-NatRichnessCal[,c(1:5,89)]
#change names
names(NatSpRichness)<-gsub("NatRichness.Plot","Plot",names(NatSpRichness))
names(NatSpRichness)<-gsub("NatRichness.Location","Location",names(NatSpRichness))
names(NatSpRichness)<-gsub("NatRichness.Group","Group",names(NatSpRichness))
names(NatSpRichness)<-gsub("NatRichness.CompactionStatus","CompactionStatus",names(NatSpRichness))
names(NatSpRichness)<-gsub("NatRichness.Surveyor","Surveyor",names(NatSpRichness))

NatSpRichnessLocplot <- ggplot(NatSpRichness,aes(x=factor(NatSpRichness$`Location`,level=c("Cleveland Trust (2012)","Dover (2001)","Snowville (1999)","Hines Hill (1991)","Rockside Road (1984)")),y=NatSpRichness$Abundance,fill=factor(NatSpRichness$`CompactionStatus`,level=c("Unripped","Ripped"))))+
  geom_violin(position=position_dodge(0.9))+
  geom_boxplot(width=0.1,position=position_dodge(0.9))+
  #ylim(0,3)+
  geom_point(position=position_jitter(seed=1,width=0.42),size=0.5)+
  geom_jitter(width=0.18,size=0.5)+
  #make sure points jitter above 0
  scale_y_continuous(breaks=c(0,1,2,3,4,5,6,7,8,9,10),limits = c(0, 10), oob = scales::squish)+
  #scale_y_continuous(breaks=seq(0,1,2),limits=c(0,2))+
  stat_summary(
    geom = "point",
    fun = "mean",
    aes(group=factor(NatSpRichness$CompactionStatus,level=c("Unripped","Ripped"))),
    position=position_dodge(0.9),
    col = "black",
    size = 3,
    shape = 24,
    fill = "red")+
  ##scale_fill_manual(name="",values=c("tomato","orange","lightblue","lightgreen"))+
  theme_bw()+
  theme(axis.text.x = element_text(angle=45, vjust=1, hjust=1))+
  theme(legend.position = "bottom",axis.text.x = element_text(size=14),axis.title.x = element_text(size=14),axis.text.y = element_text(size=14),axis.title.y = element_text(size=14),legend.text = element_text(size=14),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank())+
  labs(title="",x="Site (Year Mining Ceased)",y="Native Plant Species Abundance")+
  #add title to fill legend, change size?
  guides(fill=guide_legend(title="Compaction Status"))+
  geom_vline(xintercept=(1:4)+0.5)
#theme (plot.title = element_text(hjust=0.5))+
NatSpRichnessLocplot

NatSpRichnessLocSurplot <- ggplot(NatSpRichness,aes(x=factor(NatSpRichness$`Location`,level=c("Cleveland Trust (2012)","Dover (2001)","Snowville (1999)","Hines Hill (1991)","Rockside Road (1984)")),y=NatSpRichness$Abundance,fill=factor(NatSpRichness$`Surveyor`,level=c("Ruggles","Jones"))))+
  geom_violin(position=position_dodge(0.9))+
  geom_boxplot(width=0.1,position=position_dodge(0.9))+
  #ylim(0,3)+
  geom_point(position=position_jitter(seed=1,width=0.42),size=0.5)+
  geom_jitter(width=0.18,size=0.5)+
  #make sure points jitter above 0
  scale_y_continuous(breaks=c(0,1,2,3,4,5,6,7,8,9,10,10),limits = c(0, 10), oob = scales::squish)+
  #scale_y_continuous(breaks=seq(0,1,2),limits=c(0,2))+
  stat_summary(
    geom = "point",
    fun = "mean",
    aes(group=factor(NatSpRichness$Surveyor,level=c("Ruggles","Jones"))),
    position=position_dodge(0.9),
    col = "black",
    size = 3,
    shape = 24,
    fill = "red")+
  ##scale_fill_manual(name="",values=c("tomato","orange","lightblue","lightgreen"))+
  theme_bw()+
  theme(axis.text.x = element_text(angle=45, vjust=1, hjust=1))+
  theme(legend.position = "bottom",axis.text.x = element_text(size=14),axis.title.x = element_text(size=14),axis.text.y = element_text(size=14),axis.title.y = element_text(size=14),legend.text = element_text(size=14),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank())+
  labs(title="",x="Site (Year Mining Ceased)",y="Native Plant Species Abundance")+
  #add title to fill legend, change size?
  guides(fill=guide_legend(title="Survey Time"))+
  geom_vline(xintercept=(1:4)+0.5)
#theme (plot.title = element_text(hjust=0.5))+
NatSpRichnessLocSurplot

# surveyor/location INTERACTION SIG 0.0002***, loc sig ***, sur NOT sig 0.18
NatSpRichLocSur <- lm(NatSpRichness$Abundance~NatSpRichness$`Surveyor`*NatSpRichness$Location,data=NatSpRichness)
## NO BLOCK FACOR?? +as.factor(AmendExp$`Block`)
NatSpRichLocSuraov <- anova(NatSpRichLocSur)
NatSpRichLocSuraov
summary(NatSpRichLocSuraov)
TukeyHSD(aov(NatSpRichLocSur))

NatSpRichnessCompplot <- ggplot(NatSpRichness,aes(x=factor(NatSpRichness$`CompactionStatus`),y=NatSpRichness$Abundance,fill=factor(NatSpRichness$`Surveyor`,level=c("Ruggles","Jones"))))+
  geom_violin(position=position_dodge(0.9))+
  geom_boxplot(width=0.1,position=position_dodge(0.9))+
  geom_point(position=position_jitter(seed=1,width=0.42),size=0.5)+
  geom_jitter(width=0.18,size=0.5)+
  scale_y_continuous(breaks=c(0,1,2,3,4),limits = c(0, 4), oob = scales::squish)+
  stat_summary(
    geom = "point",
    fun = "mean",
    aes(group=factor(NatSpRichness$Surveyor,level=c("Ruggles","Jones"))),
    position=position_dodge(0.9),
    col = "black",
    size = 3,
    shape = 24,
    fill = "red")+
  ##scale_fill_manual(name="",values=c("tomato","orange","lightblue","lightgreen"))+
  theme_bw()+
  theme(axis.text.x = element_text(angle=45, vjust=1, hjust=1))+
  theme(legend.position = "bottom",axis.text.x = element_text(size=14),axis.title.x = element_text(size=14),axis.text.y = element_text(size=14),axis.title.y = element_text(size=14),legend.text = element_text(size=14),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank())+
  labs(title="",x="Compaction Status",y="Invasive Plant Species Richness")+
  guides(fill=guide_legend(title="Surveyor"))+
  geom_vline(xintercept=(1:2)+0.5)

NatSpRichnessCompplot

# compaction status VERY SIG  8.2E-16***
NatSpRichComp <- lm(NatSpRichness$Abundance~NatSpRichness$`CompactionStatus`,data=NatSpRichness)
## NO BLOCK FACOR?? +as.factor(AmendExp$`Block`)
NatSpRichCompaov <- anova(NatSpRichComp)
NatSpRichCompaov
summary(NatSpRichCompaov)
TukeyHSD(aov(NatSpRichComp))

####seeded SPECIES
#create seeded sp abundance ds
names(SeedRichness)
#aADD??? tall fescue, little bluestem, deertongue, red clover, maybe autumn olive??? Ruhm says but not in schenk?
SeedRichness<-subset(CombRichness, select = c("Plot","Location","Group","CompactionStatus","Surveyor","BigBlueStem","BirdsfootTrefoil","Crownvetch","IndianGrass","RedFescue", "SwitchGrass"))
SeedAbun<-SeedRichness[,c(6:11)]
# calculate woody sp abundance
SeedRichnessCal<-SeedAbun%>%mutate(Abundance=rowSums(.[,]))%>%
  group_by(SeedRichness$`Plot`,SeedRichness$`Location`,SeedRichness$`Group`,SeedRichness$`CompactionStatus`,SeedRichness$`Surveyor`)%>%
  summarise_all(sum)
#only plot and abundance
SeedSpRichness<-SeedRichnessCal[,c(1:5,12)]
#change names
names(SeedSpRichness)<-gsub("SeedRichness.Plot","Plot",names(SeedSpRichness))
names(SeedSpRichness)<-gsub("SeedRichness.Location","Location",names(SeedSpRichness))
names(SeedSpRichness)<-gsub("SeedRichness.Group","Group",names(SeedSpRichness))
names(SeedSpRichness)<-gsub("SeedRichness.CompactionStatus","CompactionStatus",names(SeedSpRichness))
names(SeedSpRichness)<-gsub("SeedRichness.Surveyor","Surveyor",names(SeedSpRichness))

# surveyor/location ALL 3 INTERACTION LOC SUR SIG***
SeedSpRichLocSur <- lm(SeedSpRichness$Abundance~SeedSpRichness$`Surveyor`*SeedSpRichness$Location,data=SeedSpRichness)
## NO BLOCK FACOR?? +as.factor(AmendExp$`Block`)
SeedSpRichLocSuraov <- anova(SeedSpRichLocSur)
SeedSpRichLocSuraov
summary(SeedSpRichLocSuraov)
TukeyHSD(aov(SeedSpRichLocSur))


SeedSpRichnessLocSurplot <- ggplot(SeedSpRichness,aes(x=factor(SeedSpRichness$`Location`,level=c("Cleveland Trust (2012)","Dover (2001)","Snowville (1999)","Hines Hill (1991)","Rockside Road (1984)")),y=SeedSpRichness$Abundance,fill=factor(SeedSpRichness$`Surveyor`,level=c("Ruggles","Jones"))))+
  geom_violin(position=position_dodge(0.9))+
  geom_boxplot(width=0.1,position=position_dodge(0.9))+
  #ylim(0,3)+
  geom_point(position=position_jitter(seed=1,width=0.42),size=0.5)+
  geom_jitter(width=0.18,size=0.5)+
  #make sure points jitter above 0
  scale_y_continuous(breaks=c(0,1,2,3,4,5,6,7,8,9,10,10),limits = c(0, 10), oob = scales::squish)+
  #scale_y_continuous(breaks=seq(0,1,2),limits=c(0,2))+
  stat_summary(
    geom = "point",
    fun = "mean",
    aes(group=factor(SeedSpRichness$Surveyor,level=c("Ruggles","Jones"))),
    position=position_dodge(0.9),
    col = "black",
    size = 3,
    shape = 24,
    fill = "red")+
  ##scale_fill_manual(name="",values=c("tomato","orange","lightblue","lightgreen"))+
  theme_bw()+
  theme(axis.text.x = element_text(angle=45, vjust=1, hjust=1))+
  theme(legend.position = "bottom",axis.text.x = element_text(size=14),axis.title.x = element_text(size=14),axis.text.y = element_text(size=14),axis.title.y = element_text(size=14),legend.text = element_text(size=14),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank())+
  labs(title="",x="Site (Year Mining Ceased)",y="Seeded Plant Species Abundance")+
  #add title to fill legend, change size?
  guides(fill=guide_legend(title="Survey Time"))+
  geom_vline(xintercept=(1:4)+0.5)
#theme (plot.title = element_text(hjust=0.5))+
SeedSpRichnessLocSurplot

# compaction status VERY SIG  2.2E-16***
SeedSpRichComp <- lm(SeedSpRichness$Abundance~SeedSpRichness$`CompactionStatus`,data=SeedSpRichness)
## NO BLOCK FACOR?? +as.factor(AmendExp$`Block`)
SeedSpRichCompaov <- anova(SeedSpRichComp)
SeedSpRichCompaov
summary(SeedSpRichCompaov)
TukeyHSD(aov(SeedSpRichComp))

####### DOVER ONLY analysis


#need to create jones col for native, seeded richness (sum of all woody col)
#manually keep woody col from jonesmatrix?
#combine with tom woody col already have
names(CombRichness)
#add/merge other env
##### WHY NAs now???
#SpRichnessAll<-bind_rows(SpRichness,Merge.env)
#?? watch youtube from here, need to make new matrix with abundance/plot/loc/time/rip etc?
#CombRichness$Richness<-apply(CombRichness[,3:33]>0,1,sum)

#alpha diversity, spec richness
#vegan
#use same nmds object
#need to remake data matrix? to calculate a diversity for each plot/site


## PLOT PROPORTION ANALYSIS
