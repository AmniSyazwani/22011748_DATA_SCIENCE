# NUR AMNI SYAZWANI BINTI MOHAMAD NASIR
# 22011748
library(dplyr)
library(readr)
library(readxl)
student_data <- read.csv("C:/Users/Fatin Ayuni/Downloads/student_data.csv")

#Intro---------------------------------------------------------------------------------------
View(student_data)
summary(student_data)
head(student_data,15)
tail(student_data)

#filter---------------------------------------------------------------------------------------
#1. Student fail
student_fail<- student_data %>% filter(final_exam_mark< 40)
View(student_fail)

#2. Arrange Student data
mydata<- student_data%>% filter(final_exam_mark > 40) %>% arrange(final_exam_mark)
View(mydata)
mydata1<- student_data %>% filter(final_exam_mark > 40) %>% arrange(desc(final_exam_mark))
View(mydata1)

#3. Select
mydata2 <- student_data%>% select(student_id,coursework_mark, final_exam_mark)
View(mydata2)
mydata3 <- student_data[ , c('student_id','coursework_mark','final_exam_mark')]
View(mydata3)

glimpse(mydata2) #ada data type, a bit info
summary(mydata2) # provide complete info

#4. mutate
mydata4 <- student_data%>% mutate(Total_Mark=(coursework_mark + final_exam_mark/200*100))
View(mydata4)

mydata5 <- cbind(student_data , Total_Mark = (student_data $coursework_mark + student_data$final_exam_mark/200*100))
View(mydata5)

# Descriptive Analytics--------------------------------------------------------------------
data<- iris
head(data)
str(data) #the same as iris
str(iris) # the same as data
summary(data)

A<-c(170.2, 181.5, 188.9, 163.9, 166.4, 163.7, 160.4, 175.8, 181.5)
quantile(A)
sort(A)
IQR(A) #diff between 1st quartile and 3rd 

#histogram of sepal length
hist(iris$Sepal.Length,
     main= "Histogram of Sepal Length",
     xlab = "Sepal Length (cm) ",
     ylab = "Frequency",
     col = "lightblue",
     border = "black")


#boxplot by species
boxplot(Sepal.Length ~ Species,
        data = iris,
        main = "Sepal Length By Species",
        xlab = "Species",
        ylab = "Sepal Length (cm)",
        col = c ("lightgreen","lightpink","lightyellow"))


#scatter plot
plot(iris$Sepal.Length, iris$Petal.Length,
     main = "Sepal Length vs Petal Length",
     xlab = "Sepal Length (cm)",
     ylab = "Petal Length (cm)",
     col = as.numeric(iris$Species),
     pch= 19)

legend("topleft",
       legend = levels(iris$Species),
       col =1:3,
       pch=19)

# Outliers-------------------------------------------------------------------------
players <- read.csv("C:/Users/Fatin Ayuni/Downloads/players.csv")
View(players)

is.na(players)

#median_age <- median(dfplayers$Age, na.rm =TRUE) #if age ada missing value, dia akan tukar ikut median
#dfplayers$Age[dfplayers$Age<18 |
#                dfplayers$Age>38]<-median_age
#View(dfplayers)

data<-c(30,24,26,28,29,28,27,26,32,34,13,15,14,31,29,28,24,25,30,34,35,27,30,34,44,48)
boxplot(data, main = "Boxplot")

# handling outliers
first_q<-quantile(data,0.25) 
third_q<-quantile(data,0.75)
iqr<-IQR(data)
le<-first_q - 1.5 * iqr
ue<-third_q + 1.5 * iqr

data_new<-data
data_new <- data_new[!data_new<le]
data_new <- data_new[!data_new>ue]
data_new

avg <- round(mean(data_new)) #for the purpose of example we round up value
data_new[data_new<le] <- avg
data_new[data_new>ue] <- avg
data_new

data_new <- data
data_new[data_new<le] <- le
data_new[data_new>ue] <- ue
data_new

