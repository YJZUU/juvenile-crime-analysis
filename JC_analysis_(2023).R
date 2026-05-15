### 미성년 범죄 분석 프로젝트 ###

## 1. 전체 범죄 건수 중, 미성년 범죄 비율 분석
install.packages("readxl")
install.packages("ggplot2")
library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
install.packages("ggrepel")
library(ggrepel)
install.packages("purrr")
library(purrr)

# 20년도 정리
year_20 <- read_excel("1_범죄자_연령_2020.xlsx", sheet = '총건수')
#str(year_20)
#View(year_20)

# age_a: 소년(14세~18세, 소년범죄)
age_a <- year_20 %>%
         filter(나이 >= "14세" & 나이 <= "18세")
#View(age_a)


# age_b: 성인 (19세 이상, 합계)
age_b <- year_20 %>%
         mutate(나이 = ifelse(나이 >= 19 & 나이 != "미상", "19세 이상", "미성년자")) %>%
         group_by(나이) %>%
         summarise(건수 = sum(건수)) %>% 
         filter(나이 == "19세 이상")
#View(age_b)

# + 성인 퍼센트 X

# age_c: 미상
age_c <- year_20 %>% 
         filter(나이 == "미상")
#View(age_c)


# 미성년 + 성인 소계
ab_20 <- bind_rows(age_a, age_b)
View(ab_20)


# 통합 소계
age_20 <- bind_rows(age_a, age_b, age_c)
#View(age_20)

# 통합 소계
age_list <- list(age_a, age_b, age_c)
total_20 <- bind_rows(age_list)

# + 통합 퍼센트
age_20 <- age_20 %>% 
          mutate(퍼센트 = round(건수 / sum(건수) * 100, 1))
View(age_20)



# 그래프
## 총 age_list
ggplot(data = age_20, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.5) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수 (2020)", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 1.50e+06))


## 미성년 + 성인
ggplot(data = ab_20, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.5) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 1.50e+06))

## 미성년
ggplot(data = age_a, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.5) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수 (2020)", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 15000))                                 # y축 조정

## 성인
ggplot(data = age_b, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.5) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 1.50e+06))



### %
## 미성년

# + 미성년 퍼센트
age_a_per <- age_a %>% 
             mutate(퍼센트 = round(건수 / sum(건수) * 100, 1))


ggplot(age_a_per, aes(x = 나이, y = 퍼센트)) +
       geom_col(fill = "skyblue", width = 0.5) +
       geom_line(color = "blue", group = 1) +
       geom_text(aes(label = paste0(퍼센트, "%")), vjust = -0.5, size = 4) +
       labs(title = "20년 미성년 범죄 건수(%)", x = "나이", y = "퍼센트") +
       scale_y_continuous(limits = c(0, 50)) +
       theme_minimal()


ggplot(data = age_a_per, aes(x = 나이, y = 퍼센트)) +
       geom_bar(aes(x = "", fill = 나이), width = 1, stat = "identity") +
       coord_polar("y", start = 0) +
       geom_text(aes(x = "", y = cumsum(퍼센트) - 0.5 * 퍼센트, 
                     label = paste0(round(퍼센트 / sum(퍼센트) * 100, 1), "%")), size = 4) +
       labs(title = "2020년도 연령별 범죄 건수 (미성년)") +
       theme_void() + # 배경 없애기
       theme(plot.title = element_text(hjust = 0.5)) # title 중앙 정렬

######################################## 수정 중
## 미성년 + 성인
ab_20_per <- ab_20 %>% 
             mutate(퍼센트 = round(건수 / sum(건수) * 100, 1))

str(ab_20_per)
ab_20_per

#### 막대 ok
ggplot(ab_20_per, aes(x = 나이, y = 퍼센트)) +
       geom_col(fill = "skyblue", width = 0.5) +
       geom_line(color = "blue", group = 1) +
       geom_text(aes(label = paste0(퍼센트, "%")), vjust = -0.5, size = 4) +
       labs(x = "나이", y = "퍼센트") +
       scale_y_continuous(limits = c(0, 100)) +
       theme_minimal()




ggplot(data = ab_20_per, aes(x = 나이, y = 퍼센트)) +
       geom_bar(aes(x = "", fill = 나이), width = 1, stat = "identity") +
       coord_polar("y", start = 0) +
       geom_text(aes(x = "", y = cumsum(퍼센트) - 0.5 * 퍼센트, 
                     label = paste0(round(퍼센트 / sum(퍼센트) * 100, 1), "%")), size = 4) +
       labs(title = "2020년도 연령별 범죄 건수 (미성년)") +
       theme_void() + # 배경 없애기
       theme(plot.title = element_text(hjust = 0.5)) # title 중앙 정렬









# 21년도 정리
year_21 <- read_excel("1_범죄자_연령_2021.xlsx", sheet = '총건수')
str(year_21)
View(year_21)

# age_a: 소년(14세~18세, 소년범죄)
age_a21 <- year_21 %>%
           filter(나이 >= "14세" & 나이 <= "18세")
View(age_a21)

# age_b: 성인 (19세 이상, 합계)
age_b21 <- year_21 %>%
           mutate(나이 = ifelse(나이 >= 19 & 나이 != "미상", "19세 이상", "미성년자")) %>%
           group_by(나이) %>%
           summarise(건수 = sum(건수)) %>% 
           filter(나이 == "19세 이상")
View(age_b21)

# age_c: 미상
age_c21 <- year_21 %>% 
           filter(나이 == "미상")
View(age_c21)


# 미성년 + 성인 소계
ab_21 <- bind_rows(age_a21, age_b21)
View(ab_21)


# 통합 소계
age_21 <- bind_rows(age_a21, age_b21, age_c21)
total_21 <- bind_rows(age_21)

View(total_21)

# 미성년 + 성인 ab_21
age_ab_21 <- list(age_a21, age_b21)
ab_21 <- bind_rows(age_ab_21)

# 그래프
## 총 total_21
ggplot(data = total_21, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.5) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 1.50e+06))

## 미성년 + 성인 ab_21
ggplot(data = ab_21, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.5) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 1.50e+06))


## 미성년
ggplot(data = age_a21, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.5) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수 (2021)", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 15000))

## 성인
ggplot(data = age_b21, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.5) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 1.50e+06))

### %
## 미성년

# + 미성년 퍼센트
age_a21_per <- age_a21 %>% 
               mutate(퍼센트 = round(건수 / sum(건수) * 100, 1))
View(age_a21_per)


ggplot(age_a21_per, aes(x = 나이, y = 퍼센트)) +
       geom_col(fill = "skyblue", width = 0.5) +
       geom_line(color = "blue", group = 1) +
       geom_text(aes(label = paste0(퍼센트, "%")), vjust = -0.5, size = 4) +
       labs(title = "21년 미성년 범죄 건수(%)", x = "나이", y = "퍼센트") +
       scale_y_continuous(limits = c(0, 100)) +
       theme_minimal()


## 미성년 + 성인
ab_21_per <- ab_21 %>% 
             mutate(퍼센트 = round(건수 / sum(건수) * 100, 1))
str(ab_21_per)
ab_21_per

#### 막대
ggplot(ab_21_per, aes(x = 나이, y = 퍼센트)) +
       geom_col(fill = "skyblue", width = 0.5) +
       geom_line(color = "blue", group = 1) +
       geom_text(aes(label = paste0(퍼센트, "%")), vjust = -0.5, size = 4) +
       labs(x = "나이", y = "퍼센트") +
       scale_y_continuous(limits = c(0, 100)) +
       theme_minimal()










# 22년도 정리
year_22 <- read_excel("1_범죄자_연령_2022.xlsx", sheet = '총건수')

# age_a: 소년(14세~18세, 소년범죄)
age_a22 <- year_22 %>%
           filter(나이 >= "14세" & 나이 <= "18세")
View(age_a21)

# age_b: 성인 (19세 이상, 합계)
age_b22 <- year_22 %>%
           mutate(나이 = ifelse(나이 >= 19 & 나이 != "미상", "19세 이상", "미성년자")) %>%
           group_by(나이) %>%
           summarise(건수 = sum(건수)) %>% 
           filter(나이 == "19세 이상")
View(age_b21)

# age_c: 미상
age_c22 <- year_22 %>% 
           filter(나이 == "미상")
View(age_c21)


# 미성년 + 성인 소계
ab_22 <- bind_rows(age_a22, age_b22)
View(ab_21)


# 통합 소계
age_22 <- bind_rows(age_a22, age_b22, age_c22)
total_22 <- bind_rows(age_22)

View(total_21)

# 미성년 + 성인 ab_22
age_ab_22 <- list(age_a22, age_b22)
ab_22 <- bind_rows(age_ab_22)

# 그래프
## 총 total_22
ggplot(data = total_22, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.5) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 1.60e+06))

## 미성년 + 성인 ab_22
ggplot(data = ab_22, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.5) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 1.60e+06))


## 미성년
ggplot(data = age_a22, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.5) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수 (2022)", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 20000))

## 성인
ggplot(data = age_b22, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.3) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 1.60e+06))

### %
## 미성년

# + 미성년 퍼센트
age_a22_per <- age_a22 %>% 
               mutate(퍼센트 = round(건수 / sum(건수) * 100, 1))
View(age_a22_per)


ggplot(age_a22_per, aes(x = 나이, y = 퍼센트)) +
       geom_col(fill = "skyblue", width = 0.5) +
       geom_line(color = "blue", group = 1) +
       geom_text(aes(label = paste0(퍼센트, "%")), vjust = -0.5, size = 4) +
       labs(title = "22년 미성년 범죄 건수(%)", x = "나이", y = "퍼센트") +
       scale_y_continuous(limits = c(0, 100)) +
       theme_minimal()


## 미성년 + 성인
ab_22_per <- ab_22 %>% 
             mutate(퍼센트 = round(건수 / sum(건수) * 100, 1))
str(ab_22_per)
ab_22_per

#### 막대
ggplot(ab_22_per, aes(x = 나이, y = 퍼센트)) +
       geom_col(fill = "skyblue", width = 0.5) +
       geom_line(color = "blue", group = 1) +
       geom_text(aes(label = paste0(퍼센트, "%")), vjust = -0.5, size = 4) +
       labs(x = "나이", y = "퍼센트") +
       scale_y_continuous(limits = c(0, 100)) +
       theme_minimal()





ggplot(age_a22_per, aes(x = 나이, y = 퍼센트)) +
  geom_col(fill = "skyblue", width = 0.5) +
  geom_line(color = "blue", group = 1) +
  geom_text(aes(label = paste0(퍼센트, "%")), vjust = -0.5, size = 4) +
  labs(title = "22년 미성년 범죄 건수(%)", x = "나이", y = "퍼센트") +
  scale_y_continuous(limits = c(0, 100)) +
  theme_minimal()









# 미성년 3개년 범죄 데이터(%) 합치기, 그래프
install.packages('colorspace')
library(colorspace)

crime_a <- bind_rows(age_a_per, age_a21_per, age_a22_per)
crime_a$연도 <- rep(c(2020, 2021, 2022), each = 5)
#View(crime_a)
crime_a$연도 <- factor(crime_a$연도)

ggplot(data = crime_a, aes(x = 나이, y = 퍼센트, group = 연도, color = 연도)) +
       geom_line(size = 1.3) +
       geom_point(size = 4) +
       scale_color_brewer(palette = "Set1") +
       labs(title = "20~22년 범죄소년 범죄 건수(%)", x = "나이", y = "퍼센트") +
       geom_text(aes(label = paste0(퍼센트, "%")), vjust = -0.5, size = 4, nudge_y = 0.1) +
       scale_y_continuous(limits = c(10, 30))









### 범죄 데이터 추가
### 10개년을 보기 위해 2012 ~ 2022까지의 범죄 연령 분석 예정
# 2012

# 12년도 정리
year_12 <- read_excel("1_범죄자_연령_2012.xlsx", sheet = '총건수')

# age_a: 소년(14세~18세, 소년범죄)
age_a12 <- year_12 %>%
           filter(나이 >= "14세" & 나이 <= "18세")
View(age_a12)

# age_b: 성인 (19세 이상, 합계)
age_b12 <- year_12 %>%
           mutate(나이 = ifelse(나이 >= 19 & 나이 != "미상", "19세 이상", "미성년자")) %>%
           group_by(나이) %>%
           summarise(건수 = sum(건수)) %>% 
           filter(나이 == "19세 이상")
View(age_b12)

# age_c: 미상
age_c12 <- year_12 %>% 
           filter(나이 == "미상")
View(age_c12)


# 미성년 + 성인 소계
ab_12 <- bind_rows(age_a12, age_b12)
View(ab_12)


# 통합 소계
age_12 <- bind_rows(age_a12, age_b12, age_c12)
total_12 <- bind_rows(age_12)

View(total_12)

# 미성년 + 성인 ab_12
age_ab_12 <- list(age_a12, age_b12)
ab_12 <- bind_rows(age_ab_12)

# 그래프
## 총 total_12
ggplot(data = total_12, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.5) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 2.00e+06))

## 미성년 + 성인 ab_22
ggplot(data = ab_12, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.5) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 2.00e+06))


## 미성년
ggplot(data = age_a12, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.5) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수 (2022)", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 30000))

## 성인
ggplot(data = age_b12, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.3) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 2.00e+06))

### %
## 미성년

# + 미성년 퍼센트
age_a12_per <- age_a12 %>% 
               mutate(퍼센트 = round(건수 / sum(건수) * 100, 1))
View(age_a12_per)


ggplot(age_a12_per, aes(x = 나이, y = 퍼센트)) +
       geom_col(fill = "skyblue", width = 0.5) +
       geom_line(color = "blue", group = 1) +
       geom_text(aes(label = paste0(퍼센트, "%")), vjust = -0.5, size = 4) +
       labs(title = "12년 미성년 범죄 건수(%)", x = "나이", y = "퍼센트") +
       scale_y_continuous(limits = c(0, 100)) +
       theme_minimal()







# 2013
year_13 <- read_excel("1_범죄자_연령_2013.xlsx", sheet = '총건수')

# age_a: 소년(14세~18세, 소년범죄)
age_a13 <- year_13 %>%
           filter(나이 >= "14세" & 나이 <= "18세")


# age_b: 성인 (19세 이상, 합계)
age_b13 <- year_13 %>%
           mutate(나이 = ifelse(나이 >= 19 & 나이 != "미상", "19세 이상", "미성년자")) %>%
           group_by(나이) %>%
           summarise(건수 = sum(건수)) %>% 
           filter(나이 == "19세 이상")

# age_c: 미상
age_c13 <- year_13 %>% 
           filter(나이 == "미상")


# 미성년 + 성인 소계
ab_13 <- bind_rows(age_a13, age_b13)


# 통합 소계
age_13 <- bind_rows(age_a13, age_b13, age_c13)
total_13 <- bind_rows(age_13)


# 미성년 + 성인 ab_13
age_ab_13 <- list(age_a13, age_b13)
ab_13 <- bind_rows(age_ab_13)

# 그래프
## 총 total_13
ggplot(data = total_13, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.5) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 2.00e+06))

## 미성년 + 성인 ab_13
ggplot(data = ab_13, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.5) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 2.00e+06))


## 미성년
ggplot(data = age_a13, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.5) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수 (2022)", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 30000))

## 성인
ggplot(data = age_b13, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.3) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 2.00e+06))

### %
## 미성년
# + 미성년 퍼센트
age_a13_per <- age_a13 %>% 
               mutate(퍼센트 = round(건수 / sum(건수) * 100, 1))


ggplot(age_a13_per, aes(x = 나이, y = 퍼센트)) +
       geom_col(fill = "skyblue", width = 0.5) +
       geom_line(color = "blue", group = 1) +
       geom_text(aes(label = paste0(퍼센트, "%")), vjust = -0.5, size = 4) +
       labs(title = "13년 미성년 범죄 건수(%)", x = "나이", y = "퍼센트") +
       scale_y_continuous(limits = c(0, 100)) +
       theme_minimal()







# 2014
year_14 <- read_excel("1_범죄자_연령_2014.xlsx", sheet = '총건수')

# age_a: 소년(14세~18세, 소년범죄)
age_a14 <- year_14 %>%
           filter(나이 >= "14세" & 나이 <= "18세")


# age_b: 성인 (19세 이상, 합계)
age_b14 <- year_14 %>%
           mutate(나이 = ifelse(나이 >= 19 & 나이 != "미상", "19세 이상", "미성년자")) %>%
           group_by(나이) %>%
           summarise(건수 = sum(건수)) %>% 
           filter(나이 == "19세 이상")

# age_c: 미상
age_c14 <- year_14 %>% 
           filter(나이 == "미상")


# 미성년 + 성인 소계
ab_14 <- bind_rows(age_a14, age_b14)


# 통합 소계
age_14 <- bind_rows(age_a14, age_b14, age_c14)
total_14 <- bind_rows(age_14)


# 미성년 + 성인 ab_14
age_ab_14 <- list(age_a14, age_b14)
ab_14 <- bind_rows(age_ab_14)

# 그래프
## 총 total_14
ggplot(data = total_14, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.5) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 2.00e+06))

## 미성년 + 성인 ab_14
ggplot(data = ab_14, aes(x = 나이, y = 건수)) + 
        geom_bar(stat = "identity", width = 0.5) +
        geom_text(aes(label = 건수), vjust = -0.5) +
        labs(title = "연령별 범죄 건수", x = "나이", y = "범죄 건수") +
        scale_y_continuous(limits = c(0, 2.00e+06))


## 미성년
ggplot(data = age_a14, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.5) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수 (2022)", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 30000))

## 성인
ggplot(data = age_b14, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.3) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 2.00e+06))

### %
## 미성년
# + 미성년 퍼센트
age_a14_per <- age_a14 %>% 
               mutate(퍼센트 = round(건수 / sum(건수) * 100, 1))


ggplot(age_a14_per, aes(x = 나이, y = 퍼센트)) +
       geom_col(fill = "skyblue", width = 0.5) +
       geom_line(color = "blue", group = 1) +
       geom_text(aes(label = paste0(퍼센트, "%")), vjust = -0.5, size = 4) +
       labs(title = "14년 미성년 범죄 건수(%)", x = "나이", y = "퍼센트") +
       scale_y_continuous(limits = c(0, 100)) +
       theme_minimal()






# 2015
year_15 <- read_excel("1_범죄자_연령_2015.xlsx", sheet = '총건수')

# age_a: 소년(14세~18세, 소년범죄)
age_a15 <- year_15 %>%
           filter(나이 >= "14세" & 나이 <= "18세")


# age_b: 성인 (19세 이상, 합계)
age_b15 <- year_15 %>%
           mutate(나이 = ifelse(나이 >= 19 & 나이 != "미상", "19세 이상", "미성년자")) %>%
           group_by(나이) %>%
           summarise(건수 = sum(건수)) %>% 
           filter(나이 == "19세 이상")

# age_c: 미상
age_c15 <- year_15 %>% 
           filter(나이 == "미상")


# 미성년 + 성인 소계
ab_15 <- bind_rows(age_a15, age_b15)


# 통합 소계
age_15 <- bind_rows(age_a15, age_b15, age_c15)
total_15 <- bind_rows(age_15)


# 미성년 + 성인 ab_15
age_ab_15 <- list(age_a15, age_b15)
ab_15 <- bind_rows(age_ab_15)

# 그래프
## 총 total_15
ggplot(data = total_15, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.5) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 2.00e+06))

## 미성년 + 성인 ab_15
ggplot(data = ab_15, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.5) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 2.00e+06))


## 미성년
ggplot(data = age_a15, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.5) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수 (2022)", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 30000))

## 성인
ggplot(data = age_b15, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.3) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 2.00e+06))

### %
## 미성년
# + 미성년 퍼센트
age_a15_per <- age_a15 %>% 
               mutate(퍼센트 = round(건수 / sum(건수) * 100, 1))


ggplot(age_a15_per, aes(x = 나이, y = 퍼센트)) +
       geom_col(fill = "skyblue", width = 0.5) +
       geom_line(color = "blue", group = 1) +
       geom_text(aes(label = paste0(퍼센트, "%")), vjust = -0.5, size = 4) +
       labs(title = "15년 미성년 범죄 건수(%)", x = "나이", y = "퍼센트") +
       scale_y_continuous(limits = c(0, 100)) +
       theme_minimal()








# 2016
year_16 <- read_excel("1_범죄자_연령_2016.xlsx", sheet = '총건수')

# age_a: 소년(14세~18세, 소년범죄)
age_a16 <- year_16 %>%
           filter(나이 >= "14세" & 나이 <= "18세")


# age_b: 성인 (19세 이상, 합계)
age_b16 <- year_16 %>%
           mutate(나이 = ifelse(나이 >= 19 & 나이 != "미상", "19세 이상", "미성년자")) %>%
           group_by(나이) %>%
           summarise(건수 = sum(건수)) %>% 
           filter(나이 == "19세 이상")

# age_c: 미상
age_c16 <- year_16 %>% 
           filter(나이 == "미상")


# 미성년 + 성인 소계
ab_16 <- bind_rows(age_a16, age_b16)


# 통합 소계
age_16 <- bind_rows(age_a16, age_b16, age_c16)
total_16 <- bind_rows(age_16)


# 미성년 + 성인 ab_16
age_ab_16 <- list(age_a16, age_b16)
ab_16 <- bind_rows(age_ab_16)

# 그래프
## 총 total_15
ggplot(data = total_16, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.5) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 2.00e+06))

## 미성년 + 성인 ab_16
ggplot(data = ab_16, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.5) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 2.00e+06))
    

## 미성년
ggplot(data = age_a16, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.5) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수 (2022)", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 30000))

## 성인
ggplot(data = age_b16, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.3) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 2.00e+06))

### %
## 미성년
# + 미성년 퍼센트
age_a16_per <- age_a16 %>% 
               mutate(퍼센트 = round(건수 / sum(건수) * 100, 1))


ggplot(age_a16_per, aes(x = 나이, y = 퍼센트)) +
       geom_col(fill = "skyblue", width = 0.5) +
       geom_line(color = "blue", group = 1) +
       geom_text(aes(label = paste0(퍼센트, "%")), vjust = -0.5, size = 4) +
       labs(title = "16년 미성년 범죄 건수(%)", x = "나이", y = "퍼센트") +
       scale_y_continuous(limits = c(0, 100)) +
       theme_minimal()


       



# 2017
year_17 <- read_excel("1_범죄자_연령_2017.xlsx", sheet = '총건수')

# age_a: 소년(14세~18세, 소년범죄)
age_a17 <- year_17 %>%
           filter(나이 >= "14세" & 나이 <= "18세")


# age_b: 성인 (19세 이상, 합계)
age_b17 <- year_17 %>%
           mutate(나이 = ifelse(나이 >= 19 & 나이 != "미상", "19세 이상", "미성년자")) %>%
           group_by(나이) %>%
           summarise(건수 = sum(건수)) %>% 
           filter(나이 == "19세 이상")

# age_c: 미상
age_c17 <- year_17 %>% 
           filter(나이 == "미상")


# 미성년 + 성인 소계
ab_17 <- bind_rows(age_a17, age_b17)


# 통합 소계
age_17 <- bind_rows(age_a17, age_b17, age_c17)
total_17 <- bind_rows(age_17)


# 미성년 + 성인 ab_17
age_ab_17 <- list(age_a17, age_b17)
ab_17 <- bind_rows(age_ab_17)

# 그래프
## 총 total_17
ggplot(data = total_17, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.5) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 2.00e+06))

## 미성년 + 성인 ab_16
ggplot(data = ab_17, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.5) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 2.00e+06))


## 미성년
ggplot(data = age_a17, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.5) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수 (2022)", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 30000))

## 성인
ggplot(data = age_b17, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.3) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 2.00e+06))

### %
## 미성년
# + 미성년 퍼센트
age_a17_per <- age_a17 %>% 
               mutate(퍼센트 = round(건수 / sum(건수) * 100, 1))


ggplot(age_a17_per, aes(x = 나이, y = 퍼센트)) +
       geom_col(fill = "skyblue", width = 0.5) +
       geom_line(color = "blue", group = 1) +
       geom_text(aes(label = paste0(퍼센트, "%")), vjust = -0.5, size = 4) +
       labs(title = "16년 미성년 범죄 건수(%)", x = "나이", y = "퍼센트") +
       scale_y_continuous(limits = c(0, 100)) +
       theme_minimal()







# 2018
year_18 <- read_excel("1_범죄자_연령_2018.xlsx", sheet = '총건수')

# age_a: 소년(14세~18세, 소년범죄)
age_a18 <- year_18 %>%
           filter(나이 >= "14세" & 나이 <= "18세")


# age_b: 성인 (19세 이상, 합계)
age_b18 <- year_18 %>%
           mutate(나이 = ifelse(나이 >= 19 & 나이 != "미상", "19세 이상", "미성년자")) %>%
           group_by(나이) %>%
           summarise(건수 = sum(건수)) %>% 
           filter(나이 == "19세 이상")

# age_c: 미상
age_c18 <- year_18 %>% 
           filter(나이 == "미상")


# 미성년 + 성인 소계
ab_18 <- bind_rows(age_a18, age_b18)


# 통합 소계
age_18 <- bind_rows(age_a18, age_b18, age_c18)
total_18 <- bind_rows(age_18)


# 미성년 + 성인 ab_18
age_ab_18 <- list(age_a18, age_b18)
ab_18 <- bind_rows(age_ab_18)

# 그래프
## 총 total_18
ggplot(data = total_18, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.5) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 2.00e+06))

## 미성년 + 성인 ab_18
ggplot(data = ab_18, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.5) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 2.00e+06))


## 미성년
ggplot(data = age_a18, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.5) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수 (2022)", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 30000))

## 성인
ggplot(data = age_b18, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.3) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 2.00e+06))

### %
## 미성년
# + 미성년 퍼센트
age_a18_per <- age_a18 %>% 
               mutate(퍼센트 = round(건수 / sum(건수) * 100, 1))


ggplot(age_a18_per, aes(x = 나이, y = 퍼센트)) +
       geom_col(fill = "skyblue", width = 0.5) +
       geom_line(color = "blue", group = 1) +
       geom_text(aes(label = paste0(퍼센트, "%")), vjust = -0.5, size = 4) +
       labs(title = "16년 미성년 범죄 건수(%)", x = "나이", y = "퍼센트") +
       scale_y_continuous(limits = c(0, 100)) +
       theme_minimal()








# 2019
year_19 <- read_excel("1_범죄자_연령_2019.xlsx", sheet = '총건수')

# age_a: 소년(14세~18세, 소년범죄)
age_a19 <- year_19 %>%
           filter(나이 >= "14세" & 나이 <= "18세")


# age_b: 성인 (19세 이상, 합계)
age_b19 <- year_19 %>%
           mutate(나이 = ifelse(나이 >= 19 & 나이 != "미상", "19세 이상", "미성년자")) %>%
           group_by(나이) %>%
           summarise(건수 = sum(건수)) %>% 
           filter(나이 == "19세 이상")

# age_c: 미상
age_c19 <- year_19 %>% 
           filter(나이 == "미상")


# 미성년 + 성인 소계
ab_19 <- bind_rows(age_a19, age_b19)


# 통합 소계
age_19 <- bind_rows(age_a19, age_b19, age_c19)
total_19 <- bind_rows(age_19)


# 미성년 + 성인 ab_19
age_ab_19 <- list(age_a19, age_b19)
ab_19 <- bind_rows(age_ab_19)

# 그래프
## 총 total_19
ggplot(data = total_19, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.5) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 2.00e+06))

## 미성년 + 성인 ab_19
ggplot(data = ab_19, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.5) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 2.00e+06))


## 미성년
ggplot(data = age_a19, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.5) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수 (2022)", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 30000))

## 성인
ggplot(data = age_b19, aes(x = 나이, y = 건수)) + 
       geom_bar(stat = "identity", width = 0.3) +
       geom_text(aes(label = 건수), vjust = -0.5) +
       labs(title = "연령별 범죄 건수", x = "나이", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 2.00e+06))

### %
## 미성년
# + 미성년 퍼센트
age_a19_per <- age_a19 %>% 
               mutate(퍼센트 = round(건수 / sum(건수) * 100, 1))


ggplot(age_a19_per, aes(x = 나이, y = 퍼센트)) +
       geom_col(fill = "skyblue", width = 0.5) +
       geom_line(color = "blue", group = 1) +
       geom_text(aes(label = paste0(퍼센트, "%")), vjust = -0.5, size = 4) +
       labs(title = "16년 미성년 범죄 건수(%)", x = "나이", y = "퍼센트") +
       scale_y_continuous(limits = c(0, 100)) +
       theme_minimal()







# 미성년 10개년 범죄 데이터(%) 합치기, 그래프 (2012~2022)
install.packages('colorspace')
library(colorspace)

crime_all <- bind_rows(age_a12_per, age_a13_per, age_a14_per, age_a15_per, age_a16_per, age_a17_per, age_a18_per, age_a19_per, age_a_per, age_a21_per, age_a22_per)

crime_all$연도 <- rep(c(2012, 2013, 2014, 2015, 2016, 2017, 2018, 2019, 2020, 2021, 2022), each = 5)
#View(crime_a)
crime_all$연도 <- factor(crime_all$연도)



# 색상 팔레트 정의
color_palette <- c("#E41A1C", "#377EB8", "#4DAF4A", "#984EA3", "#FF7F00", "#FFFF33", "#A65628", "#F781BF", "#999999", "#000000", "#6A3D9A")

ggplot(crime_all, aes(x = 나이, y = 퍼센트, color = as.factor(연도))) +
       geom_line(aes(group = 연도), size = 1.3) +  
       geom_point(size = 4) +
       geom_text(aes(label = paste0(퍼센트, "%")), 
                 vjust = -0.5, size = 4, nudge_y = 0.1, 
                 color = "black", family = "Arial") + 
       labs(title = "10개년 청소년 범죄 건수 (%) (12'~22')",
            x = "나이",
            y = "퍼센트",
            color = "연도") +
       scale_color_manual(values = color_palette) +  
       scale_y_continuous(limits = c(10, 30)) +
       theme_minimal() +
       theme(axis.text.x = element_text(angle = 45, hjust = 1))


ggplot(crime_all, aes(x = 나이, y = 퍼센트, color = as.factor(연도))) +
       geom_line(aes(group = 연도), size = 1.3) +  
       geom_point(size = 4) +
       geom_text(aes(label = paste0(퍼센트, "%")), 
                 vjust = -0.5, size = 4, nudge_y = 0.1, 
                 color = "black", family = "Arial") + 
       labs(title = "10개년 청소년 범죄 건수 (%) (12'~22')",
            x = "나이",
            y = "퍼센트",
            color = "연도") +
       scale_color_manual(values = color_palette) +  
       scale_y_continuous(limits = c(10, 30)) +
       theme_minimal() +
       theme(axis.text.x = element_text(angle = 45, hjust = 1))






################################




# 전체 퍼센트 평균
crime_all_avg <- crime_all %>%
                 group_by(나이) %>%
                 summarise(평균_퍼센트 = mean(퍼센트))


summary(crime_all_avg$평균_퍼센트)


ggplot(data = crime_all_avg, aes(x = 나이, y = 평균_퍼센트, group = 1, color = 평균_퍼센트)) +
       geom_line(size = 1.3) +
       geom_point(size = 4) +
       geom_text(aes(label = round(평균_퍼센트, 2)), vjust = -0.5, size = 4) +
       labs(title = "청소년 범행 평균 (10개년 평균)", x = "나이", y = "평균 퍼센트") +
       theme_minimal() +
       scale_y_continuous(limits = c(10, 30)) +
       scale_color_gradient(low = "orange", high = "red")  # 빨강에서 노랑으로 그라데이션













###################################
## 소년범죄자_단독_공범관계_분석 (12~22)
relation_22 <- read_excel("1_소년범죄자_단독_공범관계_2022.xlsx", sheet = 'Sheet1')
relation_22

# 22 단독범
solo_22 <- filter(relation_22, 유형 == "단독범")
solo_22

# 22 공범
toget_22 <- filter(relation_22, 유형 == "공범")
toget_22


relation_21 <- read_excel("1_소년범죄자_단독_공범관계_2021.xlsx", sheet = 'Sheet1')
relation_20 <- read_excel("1_소년범죄자_단독_공범관계_2020.xlsx", sheet = 'Sheet1')
relation_19 <- read_excel("1_소년범죄자_단독_공범관계_2019.xlsx", sheet = 'Sheet1')
relation_18 <- read_excel("1_소년범죄자_단독_공범관계_2018.xlsx", sheet = 'Sheet1')
relation_17 <- read_excel("1_소년범죄자_단독_공범관계_2017.xlsx", sheet = 'Sheet1')
relation_16 <- read_excel("1_소년범죄자_단독_공범관계_2016.xlsx", sheet = 'Sheet1')
relation_15 <- read_excel("1_소년범죄자_단독_공범관계_2015.xlsx", sheet = 'Sheet1')
relation_14 <- read_excel("1_소년범죄자_단독_공범관계_2014.xlsx", sheet = 'Sheet1')
relation_13 <- read_excel("1_소년범죄자_단독_공범관계_2013.xlsx", sheet = 'Sheet1')
relation_12 <- read_excel("1_소년범죄자_단독_공범관계_2012.xlsx", sheet = 'Sheet1')

solo_21 <- filter(relation_21, 유형 == "단독범")
toget_21 <- filter(relation_21, 유형 == "공범")

solo_20 <- filter(relation_20, 유형 == "단독범")
toget_20 <- filter(relation_20, 유형 == "공범")

solo_19 <- filter(relation_19, 유형 == "단독범")
toget_19 <- filter(relation_19, 유형 == "공범")

solo_18 <- filter(relation_18, 유형 == "단독범")
toget_18 <- filter(relation_18, 유형 == "공범")

solo_17 <- filter(relation_17, 유형 == "단독범")
toget_17 <- filter(relation_17, 유형 == "공범")

solo_16 <- filter(relation_16, 유형 == "단독범")
toget_16 <- filter(relation_16, 유형 == "공범")

solo_15 <- filter(relation_15, 유형 == "단독범")
toget_15 <- filter(relation_15, 유형 == "공범")

solo_14 <- filter(relation_14, 유형 == "단독범")
toget_14 <- filter(relation_14, 유형 == "공범")

solo_13 <- filter(relation_13, 유형 == "단독범")
toget_13 <- filter(relation_13, 유형 == "공범")

solo_12 <- filter(relation_12, 유형 == "단독범")
toget_12 <- filter(relation_12, 유형 == "공범")


# 10개년 유형 병합
relation_all <- rbind(relation_22, relation_21, relation_20, relation_19, relation_18, relation_17, relation_16, relation_15, relation_14, relation_13, relation_12)


relation_all$연도 <- rep(c(2022, 2021, 2020, 2019, 2018, 2017, 2016, 2015, 2014, 2013, 2012), each = 11)


# 
relation_all$연도 <- as.factor(relation_all$연도)
relation_all$건수 <- as.numeric(relation_all$건수)
str(relation_all)
relation_all



# 단독범 소계 필터링 및 요약
solo_summary <- relation_all %>%
  filter(유형 == "단독범" & 세부 == "소계") %>%
  mutate(건수 = as.numeric(건수)) %>%
  group_by(연도) %>%
  summarise(건수 = sum(건수), .groups = 'drop') %>%
  mutate(유형 = "단독범")

solo_summary

# 공공범 소계 필터링 및 요약
toget_summary <- relation_all %>%
  filter(유형 == "공범" & 세부 == "소계") %>%
  mutate(건수 = as.numeric(건수)) %>%
  group_by(연도) %>%
  summarise(건수 = sum(건수), .groups = 'drop') %>%
  mutate(유형 = "공범")

toget_summary


# 단독범 소계와 공범 소계 병합
total_summary <- bind_rows(solo_summary, toget_summary)


# 선 그래프 그리기
ggplot(total_summary, aes(x = 연도, y = 건수, color = 유형, group = 유형)) +
       geom_line() +
       geom_point() +
       geom_text(aes(label = 건수), vjust = -0.5, hjust = 0.5, color = "black") +
       labs(title = "연도별 단독범과 공범 소계(범죄소년)",
            x = "연도",
            y = "건수",
            color = "유형") +
       scale_x_continuous(breaks = seq(min(total_summary$연도), max(total_summary$연도), by = 1)) +
       scale_y_continuous(limits = c(15000, max(total_summary$건수) + 5000)) +
       theme_minimal()






# 단독범, 공범 소계 (sum) 단순 수로 비교
View(solo_summary)
View(toget_summary)

solo_sum <- sum(solo_summary$건수)
solo_sum

toget_summary <- sum(toget_summary$건수)
toget_sum <- toget_summary
toget_sum



# 단독: 390,661
# 공범: 348,905

## H0: 소년범죄는 단독범이 더 높을 것이다.
## H1: 소년범죄는 단독범보다 공범율이 더 높을 것이다.

##### 그래프로 볼 때 2012~14년 제외해서 단독범이 더 높음
##### sum 값으로 봐도 단독범이 4만 명 더 있음


# t.test() 평균 차이 검정
t_result <- t.test(solo_summary$건수, toget_summary$건수)
t_result

# p-값 출력
p_value <- t_result$p.value
p_value

## t: 평균 차이가 크지 않음
## p: 우연성이 큼 (원인 결과가 명확하지 않을 수 있음)

##### p value: 0.3088로 H0 채택
### 단, 여러 변수 있을 가능성을 분석해야 함
















### 연령대별 (소년+성인) 범행건수 추세 조사

age_range_12 <- read_excel("연령대_범죄건수_12_22.xlsx", sheet = '2012')
age_range_13 <- read_excel("연령대_범죄건수_12_22.xlsx", sheet = '2013')
age_range_14 <- read_excel("연령대_범죄건수_12_22.xlsx", sheet = '2014')
age_range_15 <- read_excel("연령대_범죄건수_12_22.xlsx", sheet = '2015')
age_range_16 <- read_excel("연령대_범죄건수_12_22.xlsx", sheet = '2016')
age_range_17 <- read_excel("연령대_범죄건수_12_22.xlsx", sheet = '2017')
age_range_18 <- read_excel("연령대_범죄건수_12_22.xlsx", sheet = '2018')
age_range_19 <- read_excel("연령대_범죄건수_12_22.xlsx", sheet = '2019')
age_range_20 <- read_excel("연령대_범죄건수_12_22.xlsx", sheet = '2020')
age_range_21 <- read_excel("연령대_범죄건수_12_22.xlsx", sheet = '2021')
age_range_22 <- read_excel("연령대_범죄건수_12_22.xlsx", sheet = '2022')

View(age_range_12)



# 12~22 소년범(14~18세) 추세
teen_12 <- age_range_12 %>%
           filter(나이 == "소년범")
teen_13 <- age_range_13 %>%
           filter(나이 == "소년범")
teen_14 <- age_range_14 %>%
           filter(나이 == "소년범")
teen_15 <- age_range_15 %>%
           filter(나이 == "소년범")
teen_16 <- age_range_16 %>%
           filter(나이 == "소년범")
teen_17 <- age_range_17 %>%
           filter(나이 == "소년범")
teen_18 <- age_range_18 %>%
           filter(나이 == "소년범")
teen_19 <- age_range_19 %>%
           filter(나이 == "소년범")
teen_20 <- age_range_20 %>%
           filter(나이 == "소년범")
teen_21 <- age_range_21 %>%
           filter(나이 == "소년범")
teen_22 <- age_range_22 %>%
           filter(나이 == "소년범")


# 12~22 20대(19~30세) 추세
range_20_12 <- age_range_12 %>%
               filter(나이 == "20대")
range_20_13 <- age_range_13 %>%
               filter(나이 == "20대")
range_20_14 <- age_range_14 %>%
               filter(나이 == "20대")
range_20_15 <- age_range_15 %>%
               filter(나이 == "20대")
range_20_16 <- age_range_16 %>%
               filter(나이 == "20대")
range_20_17 <- age_range_17 %>%
               filter(나이 == "20대")
range_20_18 <- age_range_18 %>%
               filter(나이 == "20대")
range_20_19 <- age_range_19 %>%
               filter(나이 == "20대")
range_20_20 <- age_range_20 %>%
               filter(나이 == "20대")
range_20_21 <- age_range_21 %>%
               filter(나이 == "20대")
range_20_22 <- age_range_22 %>%
               filter(나이 == "20대")


# 12~22 30대(31~40세) 추세
range_30_12 <- age_range_12 %>%
               filter(나이 == "30대")
range_30_13 <- age_range_13 %>%
               filter(나이 == "30대")
range_30_14 <- age_range_14 %>%
               filter(나이 == "30대")
range_30_15 <- age_range_15 %>%
               filter(나이 == "30대")
range_30_16 <- age_range_16 %>%
               filter(나이 == "30대")
range_30_17 <- age_range_17 %>%
               filter(나이 == "30대")
range_30_18 <- age_range_18 %>%
               filter(나이 == "30대")
range_30_19 <- age_range_19 %>%
               filter(나이 == "30대")
range_30_20 <- age_range_20 %>%
               filter(나이 == "30대")
range_30_21 <- age_range_21 %>%
               filter(나이 == "30대")
range_30_22 <- age_range_22 %>%
               filter(나이 == "30대")


# 40대
range_40_12 <- age_range_12 %>%
               filter(나이 == "40대")
range_40_13 <- age_range_13 %>%
               filter(나이 == "40대")
range_40_14 <- age_range_14 %>%
               filter(나이 == "40대")
range_40_15 <- age_range_15 %>%
               filter(나이 == "40대")
range_40_16 <- age_range_16 %>%
               filter(나이 == "40대")
range_40_17 <- age_range_17 %>%
               filter(나이 == "40대")
range_40_18 <- age_range_18 %>%
               filter(나이 == "40대")
range_40_19 <- age_range_19 %>%
               filter(나이 == "40대")
range_40_20 <- age_range_20 %>%
               filter(나이 == "40대")
range_40_21 <- age_range_21 %>%
               filter(나이 == "40대")
range_40_22 <- age_range_22 %>%
               filter(나이 == "40대")

# 50대
range_50_12 <- age_range_12 %>%
               filter(나이 == "50대")
range_50_13 <- age_range_13 %>%
               filter(나이 == "50대")
range_50_14 <- age_range_14 %>%
               filter(나이 == "50대")
range_50_15 <- age_range_15 %>%
               filter(나이 == "50대")
range_50_16 <- age_range_16 %>%
               filter(나이 == "50대")
range_50_17 <- age_range_17 %>%
               filter(나이 == "50대")
range_50_18 <- age_range_18 %>%
               filter(나이 == "50대")
range_50_19 <- age_range_19 %>%
               filter(나이 == "50대")
range_50_20 <- age_range_20 %>%
               filter(나이 == "50대")
range_50_21 <- age_range_21 %>%
               filter(나이 == "50대")
range_50_22 <- age_range_22 %>%
               filter(나이 == "50대")


# 60대 이상
range_60_12 <- age_range_12 %>%
               filter(나이 == "60대이상")
range_60_13 <- age_range_13 %>%
               filter(나이 == "60대이상")
range_60_14 <- age_range_14 %>%
               filter(나이 == "60대이상")
range_60_15 <- age_range_15 %>%
               filter(나이 == "60대이상")
range_60_16 <- age_range_16 %>%
               filter(나이 == "60대이상")
range_60_17 <- age_range_17 %>%
               filter(나이 == "60대이상")
range_60_18 <- age_range_18 %>%
               filter(나이 == "60대이상")
range_60_19 <- age_range_19 %>%
               filter(나이 == "60대이상")
range_60_20 <- age_range_20 %>%
               filter(나이 == "60대이상")
range_60_21 <- age_range_21 %>%
               filter(나이 == "60대이상")
range_60_22 <- age_range_22 %>%
               filter(나이 == "60대이상")



# 청소년 + 성인 모든 연령 10개년통합
all_range_12 <- bind_rows(range_20_12, range_30_12, range_40_12, range_50_12, range_60_12)
all_range_13 <- bind_rows(range_20_13, range_30_13, range_40_13, range_50_13, range_60_13)
all_range_14 <- bind_rows(range_20_14, range_30_14, range_40_14, range_50_14, range_60_14)
all_range_15 <- bind_rows(range_20_15, range_30_15, range_40_15, range_50_15, range_60_15)
all_range_16 <- bind_rows(range_20_16, range_30_16, range_40_16, range_50_16, range_60_16)
all_range_17 <- bind_rows(range_20_17, range_30_17, range_40_17, range_50_17, range_60_17)
all_range_18 <- bind_rows(range_20_18, range_30_18, range_40_18, range_50_18, range_60_18)
all_range_19 <- bind_rows(range_20_19, range_30_19, range_40_19, range_50_19, range_60_19)
all_range_20 <- bind_rows(range_20_20, range_30_20, range_40_20, range_50_20, range_60_20)
all_range_21 <- bind_rows(range_20_21, range_30_21, range_40_21, range_50_21, range_60_21)
all_range_22 <- bind_rows(range_20_22, range_30_22, range_40_22, range_50_22, range_60_22)


all_range <- bind_rows(all_range_12, all_range_13, all_range_14, all_range_15, all_range_16, all_range_17, all_range_18, all_range_19, all_range_20, all_range_21, all_range_22)


# 연도 열 추가
all_range_12 <- all_range_12 %>% 
                mutate(연도 = 2012)
all_range_13 <- all_range_13 %>% 
                mutate(연도 = 2013)
all_range_14 <- all_range_14 %>% 
                mutate(연도 = 2014)
all_range_15 <- all_range_15 %>% 
                mutate(연도 = 2015)
all_range_16 <- all_range_16 %>% 
                mutate(연도 = 2016)
all_range_17 <- all_range_17 %>% 
                mutate(연도 = 2017)
all_range_18 <- all_range_18 %>% 
                mutate(연도 = 2018)
all_range_19 <- all_range_19 %>% 
                mutate(연도 = 2019)
all_range_20 <- all_range_20 %>% 
                mutate(연도 = 2020)
all_range_21 <- all_range_21 %>%
                mutate(연도 = 2021)
all_range_22 <- all_range_22 %>% 
                mutate(연도 = 2022)

# 연도별 df
all_range <- bind_rows(all_range_12, all_range_13, all_range_14, all_range_15, all_range_16, all_range_17, all_range_18, all_range_19, all_range_20, all_range_21, all_range_22)

View(all_range)

# 시각화 - 선그래프
ggplot(all_range, aes(x = 연도, y = 건수, color = 나이, group = 나이)) +
       geom_line() +
       geom_point() +
       geom_text(aes(label = 건수), vjust = -0.5, hjust = 0.5, color = "black", size = 3, family = "Arial") + 
       labs(title = "연도별 단독범과 공범 소계",
            x = "연도",
            y = "건수",
            color = "나이") +
       scale_x_continuous(breaks = seq(2012, 2022, 1)) +
       theme_minimal()
    

### 퍼센트 계산

age_counts <- all_range %>%
              group_by(연도, 나이) %>%
              summarise(count = sum(건수)) %>%
              ungroup()

total_counts <- age_counts %>%
                group_by(연도) %>%
                summarise(total_count = sum(count))

all_range_per <- merge(age_counts, total_counts, by = "연도", all.x = TRUE) %>%
                 mutate(퍼센트 = (count / total_count) * 100)


ggplot(all_range_per, aes(x = 연도, y = 퍼센트, color = 나이, group = 나이)) +
       geom_line() +
       geom_point() +
       geom_text(aes(label = paste0(round(퍼센트, 1), "%")), vjust = -0.5, hjust = 0.5, color = "black", size = 3, family = "Arial") +
       labs(title = "10개년 연령대별 범죄 건수(%) (12'~22')",
            x = "연도",
            y = "퍼센트",
            color = "나이") +
       scale_x_continuous(breaks = seq(2012, 2022, 1)) +
       theme_minimal()




# 각 연령대별 총 건수 계산
total_counts_by_age <- all_range %>%
                       group_by(나이) %>%
                       summarise(total_count = sum(건수))

# 각 연도별, 연령대별 건수 계산
counts_by_year_and_age <- all_range %>%
                          group_by(연도, 나이) %>%
                          summarise(count = sum(건수)) %>%
                          ungroup()

# 각 연도별, 연령대별 퍼센트 계산
percentages <- merge(counts_by_year_and_age, total_counts_by_age, by = "나이", 
                     all.x = TRUE) %>%
               mutate(퍼센트 = (count / total_count) * 100)

# 색상 팔레트 정의
color_palette <- c("#E41A1C", "#377EB8", "#4DAF4A", "#984EA3", "#FF7F00", "#FFFF33", "#A65628", "#F781BF", "#999999", "#000000", "#6A3D9A")



ggplot(percentages, aes(x = 나이, y = 퍼센트, color = as.factor(연도))) +
  geom_line(aes(group = 연도)) +  
  geom_point() +
  geom_text(aes(label = paste0(round(퍼센트, 1), "%")), 
            vjust = -0.5, hjust = 0.5, 
            color = "black", size = 3, family = "Arial") + 
  labs(title = "10개년 연령대별 범죄 건수(%) (12'~22')",
       x = "연령대",
       y = "퍼센트",
       color = "연도") +
  scale_color_manual(values = color_palette) +  
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))  # x축 레이블을 45도 회전




ggplot(percentages, aes(x = 나이, y = 퍼센트, color = as.factor(연도))) +
  geom_line(aes(group = 연도)) +  
  geom_point() +
  geom_text(aes(label = paste0(round(퍼센트, 1), "%")), 
            vjust = -0.5, hjust = 0.5, 
            color = "black", size = 3, family = "Arial") + 
  labs(title = "10개년 연령대별 범죄 건수(%) (12'~22')",
       x = "연령대",
       y = "퍼센트",
       color = "연도") +
  scale_color_manual(values = color_palette) +  
  scale_y_continuous(limits = c(0, 20)) +  # y축 범위 설정
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))  # x축 레이블을 45도 회전







### 1
# 청소년범죄 - 왜 14년을 기점으로 공범률이 하락하고 단독범이 올라갔는지? (단독과 공범률은 비슷함)
# 특성, 정책 등 전반적인 추적 및 분석




# 일단 범죄 유형부터 조사 (년도별 구분만 있음)
library(readxl)

# 연도별 데이터 불러오기
crime_type_2012 <- read_excel("1_소년범죄자_단독_공범관계_2012.xlsx", sheet = '2012')
crime_type_2013 <- read_excel("1_소년범죄자_단독_공범관계_2013.xlsx", sheet = '2013')
crime_type_2014 <- read_excel("1_소년범죄자_단독_공범관계_2014.xlsx", sheet = '2014')
crime_type_2015 <- read_excel("1_소년범죄자_단독_공범관계_2015.xlsx", sheet = '2015')
crime_type_2016 <- read_excel("1_소년범죄자_단독_공범관계_2016.xlsx", sheet = '2016')
crime_type_2017 <- read_excel("1_소년범죄자_단독_공범관계_2017.xlsx", sheet = '2017')
crime_type_2018 <- read_excel("1_소년범죄자_단독_공범관계_2018.xlsx", sheet = '2018')
crime_type_2019 <- read_excel("1_소년범죄자_단독_공범관계_2019.xlsx", sheet = '2019')
crime_type_2020 <- read_excel("1_소년범죄자_단독_공범관계_2020.xlsx", sheet = '2020')
crime_type_2021 <- read_excel("1_소년범죄자_단독_공범관계_2021.xlsx", sheet = '2021')
crime_type_2022 <- read_excel("1_소년범죄자_단독_공범관계_2022.xlsx", sheet = '2022')

# 열 이름을 동일하게 맞추기
col_names <- c("Crime_Type", "단독범소계", "공범소계", "학교동창", "교도소·소년원동료", "직장동료", 
               "친인척", "군동료", "동네친구", "고향친구", 
               "애인", "기타")

colnames(crime_type_2012) <- col_names
colnames(crime_type_2013) <- col_names
colnames(crime_type_2014) <- col_names
colnames(crime_type_2015) <- col_names
colnames(crime_type_2016) <- col_names
colnames(crime_type_2017) <- col_names
colnames(crime_type_2018) <- col_names
colnames(crime_type_2019) <- col_names
colnames(crime_type_2020) <- col_names
colnames(crime_type_2021) <- col_names
colnames(crime_type_2022) <- col_names

# 연도 열 추가
crime_type_2012$Year <- 2012
crime_type_2013$Year <- 2013
crime_type_2014$Year <- 2014
crime_type_2015$Year <- 2015
crime_type_2016$Year <- 2016
crime_type_2017$Year <- 2017
crime_type_2018$Year <- 2018
crime_type_2019$Year <- 2019
crime_type_2020$Year <- 2020
crime_type_2021$Year <- 2021
crime_type_2022$Year <- 2022

# 10개년 유형 병합
crime_type_all <- rbind(crime_type_2012, crime_type_2013, crime_type_2014, crime_type_2015, crime_type_2016, crime_type_2017, crime_type_2018, crime_type_2019, crime_type_2020, crime_type_2021, crime_type_2022)

colnames(crime_type_all)

crime_type_all <- crime_type_all[, !is.na(colnames(crime_type_all))]
colnames(crime_type_all)

# 첫 번째 열은 문자열로 유지하고, 나머지 열과 행은 숫자로 변환
crime_type_all <- crime_type_all %>%
                  mutate(across(where(is.character), as.character),  # 문자열 열은 문자열로 유지
                         across(where(is.numeric), as.numeric))  # 숫자열은 숫자로 변환

View(crime_type_all)


# str num으로 변경
crime_type_all$단독범소계 <- as.numeric(crime_type_all$단독범소계)
crime_type_all$공범소계 <- as.numeric(crime_type_all$공범소계)
crime_type_all$학교동창 <- as.numeric(crime_type_all$학교동창)
crime_type_all$`교도소·소년원동료` <- as.numeric(crime_type_all$`교도소·소년원동료`)
crime_type_all$직장동료 <- as.numeric(crime_type_all$직장동료)
crime_type_all$친인척 <- as.numeric(crime_type_all$친인척)
crime_type_all$군동료 <- as.numeric(crime_type_all$군동료)
crime_type_all$동네친구 <- as.numeric(crime_type_all$동네친구)
crime_type_all$고향친구 <- as.numeric(crime_type_all$고향친구)
crime_type_all$애인 <- as.numeric(crime_type_all$애인)
crime_type_all$기타 <- as.numeric(crime_type_all$기타)

View(crime_type_all)



numeric_columns <- colnames(crime_type_all)[colnames(crime_type_all) != "Crime_Type" & colnames(crime_type_all) != "Year"]
crime_type_all[numeric_columns] <- lapply(crime_type_all[numeric_columns], as.numeric)


'''
# NA값 제거하기
crime_type_all <- crime_type_all %>%
                  na.omit()

View(crime_type_all)
'''


## crime_type_all에서 각 소계 제외

    


# "소계" 포함된 행 제거
crime_ty_b <- crime_type_all %>%
              filter(!apply(crime_type_all, 1, function(row) any(grepl("소계", row))))



# "단독범소계" 상위 50개 행
top_50_solo <- crime_ty_b %>%
               arrange(desc(단독범소계)) %>%
               slice_head(n = 50)

# "공범소계" 상위 50개 행
top_50_toget <- crime_ty_b %>%
                arrange(desc(공범소계)) %>%
                slice_head(n = 50)

# 결과 확인
View(top_50_solo)
View(top_50_toget)








install.packages("wordcloud")
install.packages("RColorBrewer")
install.packages("ggplot2")

library(tidyverse)
library(tidytext)
library(wordcloud)
library(RColorBrewer)
library(ggplot2)



##### solo top 50 워드클라우드
solo_text <- top_50_solo %>%
             pull(Crime_Type) %>%
             as.character() %>%
             paste(collapse = " ")


solo_text <- tibble(line = 1, text = solo_text)

solo_tidy <- solo_text %>%
  unnest_tokens(word, text)

View(solo_tidy)


solo_count <- solo_tidy %>%
              count(word, sort = TRUE)

View(solo_count)



# 꾸미기
install.packages("showtext")
library(showtext)
library(ggwordcloud)

font_add_google(name = "Nanum Gothic", family = "nanumgothic")
showtext_auto()

font_add_google(name = "Black Han Sans", family = "blackhansans")
showtext_auto()


solo_count <- solo_count %>%
              slice_max(n, n = 10)



set.seed(1234)  # 난수 제어
ggplot(solo_count, aes(label = word, size = n, color = n)) +
       geom_text_wordcloud(family = "blackhansans", seed = 1234) +
       scale_size_area(max_size = 20) +
       scale_color_gradient(low = "#66aaf2", high = "#004EA1") +
       theme_minimal() +
       theme(plot.title = element_text(size = 24, hjust = 0.5, margin = margin(b = -200))) +
       labs(title = "단독범 Top 50 Word Cloud")












##### toget top 50 워드클라우드
toget_text <- top_50_toget %>%
              pull(Crime_Type) %>%
              as.character() %>%
              paste(collapse = " ")


toget_text <- tibble(line = 1, text = toget_text)

toget_tidy <- toget_text %>%
              unnest_tokens(word, text)

View(toget_tidy)


toget_count <- toget_tidy %>%
               count(word, sort = TRUE)

View(toget_count)



# 꾸미기
toget_count <- toget_count %>%
               slice_max(n, n = 10)



set.seed(1234)  # 난수 제어
ggplot(toget_count, aes(label = word, size = n, color = n)) +
       geom_text_wordcloud(family = "blackhansans", seed = 1234) +
       scale_size_area(max_size = 20) +
       scale_color_gradient(low = "#66aaf2", high = "#004EA1") +
       theme_minimal() +
       theme(plot.title = element_text(size = 24, hjust = 0.5, margin = margin(b = -200))) +
       labs(title = "공범 Top 50 Word Cloud")

















### 2
##### 미성년 10개년(단독+공범) 동안의 범죄 유형 변화 보기


# 단독범과 공범의 합산 데이터 추가
crime_type_all <- crime_type_all %>%
                  mutate(Total_Crimes = 단독범소계 + 공범소계)


# 선택한 범죄 유형만 필터링
selected_crimes <- c("사기", "절도", "폭행", "도로교통법", "공갈", "상해")

crime_type_filter <- crime_type_all %>%
                       filter(Crime_Type %in% selected_crimes)

View(crime_type_filter)



# 단독범과 공범 데이터를 따로 요약
crime_type_summary <- crime_type_filter %>%
                      pivot_longer(cols = c("단독범소계", "공범소계"), names_to = "범죄유형", values_to = "범죄건수") %>%
                      group_by(Year, Crime_Type, 범죄유형) %>%
                      summarise(Total_Crimes = sum(범죄건수, na.rm = TRUE)) %>%
                      ungroup()

View(crime_type_summary)





# 도로교통법
ggplot(subset(crime_type_summary, Crime_Type == "도로교통법"), 
       aes(x = Year, y = Total_Crimes, color = 범죄유형)) + 
       geom_line() +
       geom_point(size = 2) +
       facet_wrap(~ Crime_Type) +
       geom_text(aes(label = Total_Crimes), vjust = -0.5, hjust = 0.5, size = 3, color = "black") +
       labs(title = "연도별 미성년 범죄 유형 변화 (단독범 vs 공범)",
            x = "연도",
            y = "범죄 건수",
            color = "범죄 유형") +
       scale_color_manual(values = color_palette) +  
       scale_y_continuous(limits = c(0, 6000)) +
       scale_x_continuous(breaks = seq(min(crime_type_summary$Year), max(crime_type_summary$Year), by = 1)) +
       theme_minimal()



# 사기
ggplot(subset(crime_type_summary, Crime_Type == "사기"), 
       aes(x = Year, y = Total_Crimes, color = 범죄유형)) + 
       geom_line() +
       geom_point(size = 2) +
       facet_wrap(~ Crime_Type) +
       geom_text(aes(label = Total_Crimes), vjust = -0.5, hjust = 0.5, size = 3, color = "black") +
       labs(title = "연도별 미성년 범죄 유형 변화 (단독범 vs 공범)",
            x = "연도",
            y = "범죄 건수",
            color = "범죄 유형") +
       scale_color_manual(values = color_palette) +  
       scale_y_continuous(limits = c(0, 6000)) +
       scale_x_continuous(breaks = seq(min(crime_type_summary$Year), max(crime_type_summary$Year), by = 1)) +
       theme_minimal()




# 폭행
ggplot(subset(crime_type_summary, Crime_Type == "폭행"), 
       aes(x = Year, y = Total_Crimes, color = 범죄유형)) + 
       geom_line() +
       geom_point(size = 2) +
       facet_wrap(~ Crime_Type) +
       geom_text(aes(label = Total_Crimes), vjust = -0.5, hjust = 0.5, size = 3, color = "black") +
       labs(title = "연도별 미성년 범죄 유형 변화 (단독범 vs 공범)",
            x = "연도",
            y = "범죄 건수",
            color = "범죄 유형") +
       scale_color_manual(values = color_palette) +  
       scale_y_continuous(limits = c(0, 7000)) +
       scale_x_continuous(breaks = seq(min(crime_type_summary$Year), max(crime_type_summary$Year), by = 1)) +
       theme_minimal()


# 공갈
ggplot(subset(crime_type_summary, Crime_Type == "공갈"), 
       aes(x = Year, y = Total_Crimes, color = 범죄유형)) + 
       geom_line() +
       geom_point(size = 2) +
       facet_wrap(~ Crime_Type) +
       geom_text(aes(label = Total_Crimes), vjust = -0.5, hjust = 0.5, size = 3, color = "black") +
       labs(title = "연도별 미성년 범죄 유형 변화 (단독범 vs 공범)",
            x = "연도",
            y = "범죄 건수",
            color = "범죄 유형") +
       scale_color_manual(values = color_palette) +  
       scale_y_continuous(limits = c(0, 2000)) +
       scale_x_continuous(breaks = seq(min(crime_type_summary$Year), max(crime_type_summary$Year), by = 1)) +
       theme_minimal()


# 상해
ggplot(subset(crime_type_summary, Crime_Type == "상해"), 
       aes(x = Year, y = Total_Crimes, color = 범죄유형)) + 
       geom_line() +
       geom_point(size = 2) +
       facet_wrap(~ Crime_Type) +
       geom_text(aes(label = Total_Crimes), vjust = -0.5, hjust = 0.5, size = 3, color = "black") +
       labs(title = "연도별 미성년 범죄 유형 변화 (단독범 vs 공범)",
            x = "연도",
            y = "범죄 건수",
            color = "범죄 유형") +
       scale_color_manual(values = color_palette) +  
       scale_y_continuous(limits = c(0, 4500)) +
       scale_x_continuous(breaks = seq(min(crime_type_summary$Year), max(crime_type_summary$Year), by = 1)) +
       theme_minimal()



# 절도
ggplot(subset(crime_type_summary, Crime_Type == "절도"), 
       aes(x = Year, y = Total_Crimes, color = 범죄유형)) + 
       geom_line() +
       geom_point(size = 2) +
       facet_wrap(~ Crime_Type) +
       geom_text(aes(label = Total_Crimes), vjust = -0.5, hjust = 0.5, size = 3, color = "black") +
       labs(title = "연도별 미성년 범죄 유형 변화 (단독범 vs 공범)",
            x = "연도",
            y = "범죄 건수",
            color = "범죄 유형") +
       scale_color_manual(values = color_palette) +  
       scale_y_continuous(limits = c(3500, 30000)) +
       scale_x_continuous(breaks = seq(min(crime_type_summary$Year), max(crime_type_summary$Year), by = 1)) +
       theme_minimal()












### 2
# 미성년 + 성인 범죄 10개년 조사 후, 14년을 기준 40대, 60대의 이상 수치 확인
# 14년도의 평균값 10% / 40대 17% / 60대 3.9%
# 왜? (특성, 정책)
# 줄어들만한 이유가 있었으면 = 적용하기
# 증가한 이유가 있었으면 = 원인이 뭔지









### !!!!!!!!!!!!!!!!!!!!!!!!!!
# 소년범의 14-15년도와 관련이 있는지 연관성 분석 필요



























########### 2014 년도 단독범 - 공범 top 범죄유형 보기
crime_type_2014

colnames(crime_type_2014)

crime_type_2014 <- crime_type_2014[, !is.na(colnames(crime_type_2014))]
colnames(crime_type_2014)

# 첫 번째 열은 문자열로 유지하고, 나머지 열과 행은 숫자로 변환
crime_type_2014 <- crime_type_2014 %>%
                   mutate(across(where(is.character), as.character),  # 문자열 열은 문자열로 유지
                   across(where(is.numeric), as.numeric))  # 숫자열은 숫자로 변환

View(crime_type_2014)


# str num으로 변경
crime_type_2014$단독범소계 <- as.numeric(crime_type_2014$단독범소계)
crime_type_2014$공범소계 <- as.numeric(crime_type_2014$공범소계)
crime_type_2014$학교동창 <- as.numeric(crime_type_2014$학교동창)
crime_type_2014$`교도소·소년원동료` <- as.numeric(crime_type_2014$`교도소·소년원동료`)
crime_type_2014$직장동료 <- as.numeric(crime_type_2014$직장동료)
crime_type_2014$친인척 <- as.numeric(crime_type_2014$친인척)
crime_type_2014$군동료 <- as.numeric(crime_type_2014$군동료)
crime_type_2014$동네친구 <- as.numeric(crime_type_2014$동네친구)
crime_type_2014$고향친구 <- as.numeric(crime_type_2014$고향친구)
crime_type_2014$애인 <- as.numeric(crime_type_2014$애인)
crime_type_2014$기타 <- as.numeric(crime_type_2014$기타)

View(crime_type_2014)



numeric_columns <- colnames(crime_type_2014)[colnames(crime_type_2014) != "Crime_Type" & colnames(crime_type_2014) != "Year"]
crime_type_2014[numeric_columns] <- lapply(crime_type_2014[numeric_columns], as.numeric)

crime_type_2014



# "소계" 포함된 행 제거
crime_type_14 <- crime_type_2014 %>%
                 filter(!apply(crime_type_2014, 1, function(row) any(grepl("소계", row))))



# "단독범소계" 상위 10개 행
top_14_solo <- crime_type_14 %>%
               arrange(desc(단독범소계)) %>%
               slice_head(n = 10)


top_14_toget <- crime_type_14 %>%
                arrange(desc(공범소계)) %>%
                slice_head(n = 10)



# 결과 확인
View(top_14_solo)



# 시각화

library(tidyverse)
library(tidytext)
library(wordcloud)
library(RColorBrewer)
library(ggplot2)


'''
##### solo top 50 워드클라우드
solo_text_14 <- top_14_solo %>%
                pull(Crime_Type) %>%
                as.character() %>%
                paste(collapse = " ")


solo_text_14 <- tibble(line = 1, text = solo_text_14)

solo_tidy_14 <- solo_text_14 %>%
                unnest_tokens(word, text)

View(solo_tidy_14)

solo_count_14 <- solo_tidy_14 %>%
                 count(word, sort = TRUE)

View(solo_count_14)
'''


# 14년도 단독범 범죄유형 top 10
# df 오름차순으로 정렬
top_14_solo <- top_14_solo %>%
               arrange(desc(단독범소계))



ggplot(data = top_14_solo, aes(x = reorder(Crime_Type, -단독범소계), y = 단독범소계)) + 
       geom_col() +
       geom_bar(stat = "identity", width = 0.5) +
       geom_text(aes(label = 단독범소계), vjust = -0.5) +
       labs(title = "2014 단독범 범죄유형 Top 10", x = "유형", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 10000))








# 14년도 공범 범죄유형 top 10
top_14_toget <- top_14_toget %>%
               arrange(desc(공범소계))

ggplot(data = top_14_toget, aes(x = reorder(Crime_Type, -공범소계), y = 공범소계)) + 
       geom_col() +
       geom_bar(stat = "identity", width = 0.5) +
       geom_text(aes(label = 공범소계), vjust = -0.5) +
       labs(title = "2014 공범 범죄유형 Top 10", x = "유형", y = "범죄 건수") +
       scale_y_continuous(limits = c(0, 20000))













##### toget top 50 워드클라우드
toget_text <- top_50_toget %>%
  pull(Crime_Type) %>%
  as.character() %>%
  paste(collapse = " ")


toget_text <- tibble(line = 1, text = toget_text)

toget_tidy <- toget_text %>%
  unnest_tokens(word, text)

View(toget_tidy)


toget_count <- toget_tidy %>%
  count(word, sort = TRUE)

View(toget_count)



# 꾸미기
toget_count <- toget_count %>%
  slice_max(n, n = 10)



set.seed(1234)  # 난수 제어
ggplot(toget_count, aes(label = word, size = n, color = n)) +
  geom_text_wordcloud(family = "blackhansans", seed = 1234) +
  scale_size_area(max_size = 20) +
  scale_color_gradient(low = "#66aaf2", high = "#004EA1") +
  theme_minimal() +
  theme(plot.title = element_text(size = 24, hjust = 0.5, margin = margin(b = -200))) +
  labs(title = "공범 Top 50 Word Cloud")

















