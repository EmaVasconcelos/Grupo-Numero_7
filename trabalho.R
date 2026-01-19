library(dplyr)
library(ggplot2)
library(viridis)
df <- read.csv('dataset_novo.csv')

#Existe uma correlação entre idade e o nível de estresse mental? Estudantes mais velhos têm níveis de estresse mais altos?
cor.test(df$Age,df$Mental.Stress.Level,method='pearson')

ggplot(df,aes(x=Age,y=Mental.Stress.Level))+geom_point()+geom_smooth(method='lm',se=TRUE,color='pink')+labs(title='Idade vs Nível de stress mental',x='Idade',y='Nível de stress mental')

modelo<-lm(Mental.Stress.Level~Age,data=df)
summary(modelo)

#Como o gênero influencia o nível de estresse mental e a qualidade do sono? 

ggplot(df,aes(x=Gender,y=Mental.Stress.Level))+geom_boxplot(fill="pink")+labs(title="Nível de stress mental por gênero",x="Gênero",y="Stress")
ggplot(df, aes(x = Sleep.Duration..Hours.per.night., y = Mental.Stress.Level)) + geom_point(color = "black") + geom_smooth(method = "lm", color = "pink", se = TRUE) + labs(title = "Relação entre Qualidade do Sono e Nível de Stress",x = "Horas de Sono por Noite",y = "Nível de Stress Mental")

df1<-df[df$Gender %in% c("Non-binary", "Female"),]

  
kruskal.test(Mental.Stress.Level ~ Gender,data=df)
ks.test(Mental.Stress.Level ~ Gender,data=df1)
cor.test(df$Sleep.Duration..Hours.per.night.,df$Mental.Stress.Level,method='spearman')

#Existe uma correlação entre o uso de substâncias (drogas, álcool, etc.) e o nível de estresse ou distúrbios cognitivos? 
ggplot(df, aes(x = Substance.Use, y = Mental.Stress.Level,fill =Substance.Use )) + geom_boxplot() +scale_fill_viridis_d(option = "plasma")+ labs(title = "Uso de Substâncias vs Stress Mental", x = "Uso de Substâncias", y = "Stress Mental") 

df2<-df[df$Substance.Use %in% c("Low", "Very high"),]
kruskal.test(Mental.Stress.Level ~ Substance.Use, data = df)
ks.test(Mental.Stress.Level ~ Substance.Use,data=df2)

#Como o apoio familiar e a pressão do casal afetam o nível de stress mental?
stress_mental<-lm(Mental.Stress.Level ~ Family.Support + Relationship.Stress, data=df)
summary(stress_mental)

library(ggplot2)

ggplot(df, aes(x = Family.Support, y = Mental.Stress.Level)) +
  geom_boxplot(fill = "pink", color = "red") +
  labs(
    title = "Nível de Stress Mental por Apoio Familiar",
    x = "Apoio Familiar",
    y = "Nível de Stress Mental"
  ) +
  theme_minimal()

ggplot(df, aes(x = Relationship.Stress, y = Mental.Stress.Level)) +
  geom_boxplot(fill = "lightblue", color = "darkblue") +
  labs(
    title = "Nível de Stress Mental por Nível de Pressão do Casal",
    x = "Pressão do casal",
    y = "Nível de Stress Mental"
  ) +
  theme_minimal()

#Estudantes com alto apoio familiar têm um nível de Stress Mental mais baixo do que os que têm baixo apoio familiar? 
# Teste t de student

alto_apoio <- subset(df, Family.Support %in% c("High", "Very high"))$Mental.Stress.Level
baixo_apoio <- subset(df, Family.Support %in% c("Very low", "Low"))$Mental.Stress.Level

t.test(alto_apoio, baixo_apoio, alternative = "less", var.equal = FALSE)

df %>%
  group_by(Family.Support) %>%
  summarise(
    mean_stress = mean(Mental.Stress.Level, na.rm = TRUE),
    se = sd(Mental.Stress.Level, na.rm = TRUE) / sqrt(n())
  ) %>%
  ggplot(aes(x = Family.Support, y = mean_stress)) +
  geom_point(size = 3, color = "steelblue") +
  geom_errorbar(aes(ymin = mean_stress - se, ymax = mean_stress + se), width = 0.2) +
  labs(
    title = "Stress Mental por Apoio Familiar",
    x = "Apoio Familiar",
    y = "Stress Mental Médio"
  ) +
  theme_minimal()


#Existe uma correlação entre a Qualidade da Dieta e o nível de Stress mental?
alta_qual.dieta <- subset(df, Diet.Quality %in% c("High quality", "Very high quality"))$Mental.Stress.Level
baixa_qual.dieta <- subset(df, Diet.Quality %in% c("Very low quality", "Low quality"))$Mental.Stress.Level

t.test(alta_qual.dieta, baixa_qual.dieta, alternative = "less", var.equal = FALSE)


df %>%
  group_by(Diet.Quality) %>%
  summarise(mean_stress = mean(Mental.Stress.Level, na.rm = TRUE)) %>%
  ggplot(aes(x = Diet.Quality, y = mean_stress)) +
  geom_col(fill = "salmon") +
  labs(
    title = "Stress Mental por Qualidade da Dieta",
    x = "Qualidade da Dieta",
    y = "Stress Mental"
  ) +
  theme_minimal()

# Scatter plot: Uso de Redes Sociais vs Horas de Estudo
ggplot(df, aes(x = Social.Media.Usage..Hours.per.day., y = Study.Hours.Per.Week)) +
  geom_point(color = "blue", alpha = 0.6) +
  geom_smooth(method = "lm", se = TRUE, color = "red") +
  labs(title = "Uso de Redes Sociais vs. Horas de Estudo",
       x = "Horas em Redes Sociais por Dia",
       y = "Horas de Estudo por Semana")

# Regressão linear: Estudo ~ Redes Sociais
modelo_estudo <- lm(Study.Hours.Per.Week ~ Social.Media.Usage..Hours.per.day., data = df)
summary(modelo_estudo)

# Scatter plot: Redes Sociais vs GPA
ggplot(df, aes(x = Social.Media.Usage..Hours.per.day., y = Academic.Performance..GPA.)) +
  geom_point(color = "darkgreen", alpha = 0.6) +
  geom_smooth(method = "lm", se = TRUE, color = "orange") +
  labs(title = "Uso de Redes Sociais vs. GPA",
       x = "Horas em Redes Sociais por Dia",
       y = "GPA")

# Regressão linear: GPA ~ Redes Sociais
modelo_gpa <- lm(Academic.Performance..GPA. ~ Social.Media.Usage..Hours.per.day., data = df)
summary(modelo_gpa)

# Correlação com stress mental
cor(df$Social.Media.Usage..Hours.per.day., df$Mental.Stress.Level, use = "complete.obs", method = "pearson")
