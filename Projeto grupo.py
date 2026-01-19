import pandas as pd
import seaborn as sns
import matplotlib.pyplot as plt
import statsmodels.formula.api as smf

#alterações no dataframe
df= pd.read_csv('Student_Mental_Stress_and_Coping_Mechanisms.csv')
df.columns = df.columns.str.strip()

df["Gender"] = df["Gender"].apply(lambda x: x if x in ["Male", "Female", "Non-binary"] else "Other")
df["Family Support"]=df["Family Support"].replace({1:"Very low",2:"Low",3:"Moderate",4:"High",5:"Very high"})
df["Financial Stress"]=df["Financial Stress"].replace({1:"Very low",2:"Low",3:"Moderate",4:"High",5:"Very high"})
df["Peer Pressure"]=df["Peer Pressure"].replace({1:"Very low",2:"Low",3:"Moderate",4:"High",5:"Very high"})
df["Relationship Stress"]=df["Relationship Stress"].replace({1:"Very low",2:"Low",3:"Moderate",4:"High",5:"Very high"})
df["Diet Quality"]=df["Diet Quality"].replace({1:"Very low quality",2:"Low quality",3:"Moderate quality",4:"High quality",5:"Very high"})
df["Cognitive Distortions"]=df["Cognitive Distortions"].replace({1:"Very low",2:"Low",3:"Moderate",4:"High",5:"Very high"})
df["Substance Use"]=df["Substance Use"].replace({1:"Very low",2:"Low",3:"Moderate",4:"High",5:"Very high"})

df.to_csv("dataset_novo.csv", index=False)

#impacto dos fatores no GPA
df= pd.read_csv('Student_Mental_Stress_and_Coping_Mechanisms.csv')
df.columns = df.columns.str.strip()

colunas = [
    'Sleep Duration (Hours per night)',
    'Physical Exercise (Hours per week)',
    'Social Media Usage (Hours per day)',
    'Study Hours Per Week',
    'Family Support',
    'Financial Stress',
    'Peer Pressure',
    'Relationship Stress',
    'Mental Stress Level']
coluna_alvo = 'Academic Performance (GPA)'

correlacoes = df[colunas].apply(lambda x: x.corr(df[coluna_alvo]))

print(correlacoes)

plt.figure(figsize=(10, 6))
correlacoes.sort_values(ascending=False).plot(kind='barh', color='pink')
plt.title('Impacto dos Fatores no GPA(Performance Académica)')
plt.ylabel('Correlação com GPA')
plt.xlabel('Fatores')
plt.xticks(rotation=45, ha='right')
plt.axvline(x=0, color='black', linewidth=1)
plt.tight_layout()
plt.savefig('gráficoGPA.png', dpi=300, bbox_inches='tight')
plt.show()


#Coping Mechanisms e Mental Stress Level
df=pd.read_csv("dataset_novo.csv")
df = df.dropna(subset=["Stress Coping Mechanisms", "Mental Stress Level"])
model = smf.ols('Q("Mental Stress Level") ~ C(Q("Stress Coping Mechanisms"))', data=df).fit()
print(model.summary())

sns.boxplot(data=df, x="Stress Coping Mechanisms", y="Mental Stress Level", palette="pastel")
plt.title("Mecanismos para aliviar o stress vs Stress Mental")
plt.xlabel("Mecanismos para aliviar o stress")
plt.ylabel("Nível de Stress Mental")
plt.show()