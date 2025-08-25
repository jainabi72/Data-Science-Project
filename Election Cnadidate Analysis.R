library(dplyr)
library(plotrix)
library(ggplot2)
library(randomForest)
library(rpart)
library(rpart.plot)

df <- read.csv('C:\\Users\\sh973\\Downloads\\Das.csv')
colnames(df)

summary(df)

# remove missing values
df1 <- df[which(df$NAME != "NOTA"),]
df1$PARTY <- as.factor(as.character(df1$PARTY))
summary(df1)

# EDA
unique(df$STATE)


### visulization ###

df_win <- df1[which(df1$WINNER==1),]
df_lose <- df1[which(df1$WINNER == 0),]

# 1. Party
par(las=2)
party_impact <- rbind(table(df_win$PARTY), table(df1$PARTY) - table(df_win$PARTY))
bar <- barplot(party_impact,main = "Candidates by Party", col = c('red', 'yellow'), 
               ylim = c(0,max(table(df1$PARTY))+10),cex.names =0.5, las=2, 
               xlab = "Party", ylab = "Number of Candidates")
text(bar,table(df1$PARTY)+5,labels=as.character(table(df1$PARTY)),cex = 0.5)
legend("topright",legend = c("win","lose"),lty = c(1,1),lwd = 2,col = c('red',"yellow"),cex = 0.9)
win_rate <- table(df_win$PARTY)/table(df1$PARTY)
plot(sort(win_rate), cex.axis = 0.6, xlab = "Party",ylab = "Winning Rate")
abline(h = 0.75)
abline(h = 0.25)
high_party <- names(win_rate)[win_rate > 0.75]
med_party <- names(win_rate)[win_rate > 0.25 & win_rate <= 0.75]
low_party <- names(win_rate)[win_rate <= 0.25]
df1$party_wintype <- rep('low', nrow(df1))
df1$party_wintype[df1$PARTY %in% high_party] <- 'high'
df1$party_wintype[df1$PARTY %in% med_party] <- 'med'
table(df1$party_wintype)

# 2. constitency
uni_state <- unique(df1$STATE)
num_cont <- sapply(uni_state, function(x){
  idx_temp <- which(df1$STATE == x)
  length(unique(df1$CONSTITUENCY[idx_temp]))
})
names(num_cont) <- uni_state
cols <- heat.colors(length(levels(as.factor(num_cont))), rev = TRUE)
cols_idx <- sapply(as.factor(num_cont), function(x){
  as.numeric(x)
})
par(mai=c(1.62,0.82,0.82,0.42), mgp=c(5,1,0))
bar1 <- barplot(num_cont,cex.names = 0.6,las=2, col=cols[cols_idx], ylim = c(0,max(num_cont)+2),
                xlab = "State",
                main = "Number of Constituencies in Each State") 
text(bar1,num_cont+1,labels=as.character(num_cont),cex = 0.5)
mtext("Number of Constituencies", side=2, line=3)

# 3. education
par(mai=c(1.02,0.82,0.82,0.42), mgp=c(3,1,0)) # default
par(las=1)
table(df1$EDUCATION)

df1$EDUCATION <- gsub("\n","",df1$EDUCATION)
df_win$EDUCATION <- gsub("\n","",df_win$EDUCATION)
df_lose$EDUCATION <- gsub("\n","",df_lose$EDUCATION)

edu <- as.data.frame(table(df1$EDUCATION), stringsAsFactors = FALSE)
edu_win <- as.data.frame(table(df_win$EDUCATION), stringsAsFactors = FALSE)
edu_lose <- as.data.frame(table(df_lose$EDUCATION), stringsAsFactors = FALSE)
edu <- left_join(edu,edu_win, by = 'Var1')
edu <- left_join(edu,edu_lose, by = 'Var1')
edu[is.na(edu[,3]),3] <- 0
edu$degper <- edu$Freq.y/edu$Freq.x

edu_prop <- as.numeric(t(as.matrix(edu[,5])))
barp(edu_prop, names.arg = edu$Var1,
     col = c('orange', 'orange', 'purple', 'purple', 'blue', 'blue',
             'blue', 'purple', 'purple', 'purple', 'pink', 'blue'),
     xlab = "Education Levels", ylab = "Winning Rate in Each Level",
     main = "Winning Rate and Distribution of Education Levels")
points(edu$Freq.y/sum(edu$Freq.y), col = 'red', pch = 19, cex = 2)
lines(edu$Freq.y/sum(edu$Freq.y), col = 'red', lwd = 4)
points(edu$Freq/sum(edu$Freq), col = 'green', pch = 19, cex = 2)
lines(edu$Freq/sum(edu$Freq), col = 'green', lwd = 4)
legend("topleft",legend = c("win","lose"),lty = c(1,1),lwd = 2,col = c('red','green'),cex = 0.9)

Adv_edu <- edu$Var1[c(5,6,7,12)]
High_edu <- edu$Var1[c(1,2)]
Low_edu <- edu$Var1[c(3,4,8,9,10)]
Others_edu <- edu$Var1[11]
df1$edu_level <- rep('Adv_edu', nrow(df1))
df1$edu_level[df1$EDUCATION %in% High_edu] <- 'High_edu'
df1$edu_level[df1$EDUCATION %in% Low_edu] <- 'Low_edu'
df1$edu_level[df1$EDUCATION %in% Others_edu] <- 'Others_edu'
table(df1$edu_level)

# 4.symbols
sym <- as.data.frame(table(as.character(df1$SYMBOL)), stringsAsFactors = FALSE)
sym_lose <- as.data.frame(table(as.character(df_lose$SYMBOL)), stringsAsFactors = FALSE)
sym_win <- as.data.frame(table(as.character(df_win$SYMBOL)), stringsAsFactors = FALSE)
sym <- left_join(sym,sym_lose, by = "Var1")
sym <- left_join(sym,sym_win, by = "Var1")
colnames(sym) <- c("Var1","total","lose","win")
sym$lose[is.na(sym$lose)] <- 0
sym$win[is.na(sym$win)] <- 0
idx <- sort(sym$win,index.return = TRUE)
sym <- sym[idx$ix,]

sym$prop <- sym$win/sym$total
sym_prop <- t(as.matrix(sym[,5]))
colnames(sym_prop) <- sym$Var1
par(mai=c(2.42,0.82,0.82,0.42), mgp=c(9,1,0))
par(las=2)
barp(sym_prop,names.arg = colnames(sym_prop), col = "grey70", cex.axis = 0.7, 
     xlab = "Symbols", main = "WInning Rate and Distribution of Election Symbols")
points(sym$win/sum(sym$win), col = 'red', pch = 19)
lines(sym$win/sum(sym$win), col = 'red', lwd = 2)
points(sym$lose/sum(sym$lose), col = 'green', pch = 19)
lines(sym$lose/sum(sym$lose), col = 'green', lwd = 2)
legend("topleft",legend = c("win","lose"),lty = c(1,1),lwd = 2,col = c('red','green'),cex = 0.9)

# 5.Age
par(mai=c(1.02,0.82,0.82,0.42), mgp=c(3,1,0)) # default
par(las = 1)
par(mfrow = c(1,1))

age <- as.data.frame(table(df_win$AGE))
age_lose <- as.data.frame(table(df_lose$AGE))
plot(table(df_lose$AGE), type = "l",xlab = "Age", ylab = "Frequency", main = "Age Distribution of Candidates Winning and Losing")
lines(as.numeric(names(table(df_win$AGE))), as.numeric(table(df_win$AGE)), col='red', pch=19)
legend("topright",legend = c("win","lose"),lty = c(1,1),lwd = 2,col = c('red','black'),cex = 0.9)

par(mfrow = c(1,2))
plot(df1$AGE, df1$WINNER, xlab = "Age", ylab = "Winning Rate")
boxplot(df1$AGE ~ as.factor(df1$WINNER),
        col=c("blue","orange"),names=c("lose","win"),xlab = "", ylab = "Age",varwidth=TRUE)

# 6.Category
cat <- as.data.frame(table(as.character(df1$CATEGORY)), stringsAsFactors = FALSE)
cat_win <- as.data.frame(table(as.character(df_win$CATEGORY)), stringsAsFactors = FALSE)
cat_lose <- as.data.frame(table(as.character(df_lose$CATEGORY)), stringsAsFactors = FALSE)
cat <- left_join(cat,cat_win,by = "Var1")
cat <- left_join(cat,cat_lose,by = "Var1")
colnames(cat) <- c("Var1","total","win","lose")

cat$winper <- round(cat$win/sum(cat$win),3)
cat$loseper <- round(cat$lose/sum(cat$lose),3)
cat$prop <- round(cat$win/cat$total,3)
par(las=1)
par(mfrow = c(1,1))
bar2 <- barp(t(as.matrix(cat[,5:6])),names.arg=cat$Var1, col = c('red','green'),xlab = "Category", 
             ylab = "Proportion", main = "Winning and Losing Candiadtes by Categories")
points(bar2$x[1,]+0.2,t(as.matrix(cat[,7])),col = 'blue',pch = 19, cex = 2)
lines(bar2$x[1,]+0.2,t(as.matrix(cat[,7])),col = 'blue', lwd = 4)
text(bar2$x[1,]+0.2,t(as.matrix(cat[,7]))+0.07,labels=as.character(cat$prop),cex = 1)
legend("topright",legend = c("win","lose"),lty = c(1,1),lwd = 2,col = c('red','green'),cex = 1)

# 7. gender
gen <- as.data.frame(table(as.character(df1$GENDER)), stringsAsFactors = FALSE)
gen_win <- as.data.frame(table(as.character(df_win$GENDER)), stringsAsFactors = FALSE)
gen <-left_join(gen, gen_win, by = "Var1")
colnames(gen) <- c("Var1","total","win")

bar3 <- barplot(t(as.matrix(gen[,2:3])), names.arg = gen$Var1, beside = T, col = c("blue","red"),
                ylab = "Number",main = "Total and Winning Candidates by Gender")
text(bar3[2,], gen[,3]+50,labels = as.character(round((gen$win/gen$total),2)),cex=0.7)
legend("topleft",legend = c("total", "win"),lty = c(1,1),lwd = 2,col = c('blue','red'),cex = 0.9 )

# 8. Criminal Cases
# Step 1: Convert CRIMINAL.CASES to numeric and handle non-numeric values
df1$CRIMINAL.CASES <- suppressWarnings(as.numeric(df1$CRIMINAL.CASES))
df1 <- df1[!is.na(df1$CRIMINAL.CASES), ]  # Remove rows with NA values in CRIMINAL.CASES

# Step 2: Classify candidates based on criminal cases
df1$crim_class <- ifelse(df1$CRIMINAL.CASES == 0, "Good", "Bad")

# Step 3: Create a summary table for total and winning candidates by criminal status
cri <- as.data.frame(cbind(table(df1$crim_class), 
                           table(df1[which(df1$WINNER == 1), ]$crim_class)))

# Step 4: Calculate win rates for "Good" and "Bad" candidates
gwinrate <- length(which(df1$crim_class == 'Good' & df1$WINNER == 1)) / 
  length(which(df1$crim_class == 'Good'))
bwinrate <- length(which(df1$crim_class == 'Bad' & df1$WINNER == 1)) / 
  length(which(df1$crim_class == 'Bad'))

# Step 5: Barplot for total and winning candidates by criminal status
bar4 <- barplot(t(as.matrix(cri)), beside = TRUE, col = c("blue", "red"),
                ylab = "Number of candidates", main = "Criminal Status of Candidates")
legend("topleft", legend = c("Total", "Win"), lty = c(1, 1), lwd = 2, 
       col = c("blue", "red"), cex = 0.9)
text(bar4[2, ], cri[, 2] + 50, 
     labels = c(as.character(round(bwinrate, 2)), as.character(round(gwinrate, 2))), 
     cex = 1)

# Step 6: Calculate the total number of criminal cases by party
uni_party <- unique(as.character(df1$PARTY))
num_cases <- sapply(uni_party, function(x) {
  idx_temp <- which(as.character(df1$PARTY) == x)
  sum(df1$CRIMINAL.CASES[idx_temp], na.rm = TRUE)  # Handle NA values
})
names(num_cases) <- uni_party

# Step 7: Define colors for parties based on the number of criminal cases
cols <- heat.colors(length(num_cases), rev = TRUE)
cols_idx <- rank(num_cases)  # Rank used for color indexing

# Step 8: Barplot for criminal cases by party
par(mai = c(1.62, 0.82, 0.82, 0.42), mgp = c(5, 1, 0))
barplot(num_cases, cex.names = 0.6, las = 2, col = cols[cols_idx], 
        ylim = c(0, max(num_cases) + 2),
        xlab = "Party", ylab = "Number of Criminal Cases",
        main = "Criminal Cases by Party")
