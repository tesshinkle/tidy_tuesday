import pydytuesday
import pandas as pd
import seaborn as sns

pydytuesday.get_date('2026-12-15')

clean_table = pd.read_csv('clean_table.csv')

clean_table

print(clean_table.head(10))
print(clean_table.tail(10))
print(clean_table.info())
print(clean_table.describe())

#pd.set_option('display.max_columns', None) 

clean_table["gender"] = clean_table["gender"].astype("category")

clean_table['born'] = clean_table['lifetime'].str.extract(r'(\d{4})', expand=False)
clean_table['died'] = clean_table['lifetime'].str.extract(r'[-–—]\s*(\d{4})', expand=False)

clean_table['born'] = clean_table['born'].astype("Int64")
clean_table['died'] = clean_table['died'].astype("Int64")


clean_table.info()
clean_table.head(6)

# Question 1
print(clean_table['gender'].value_counts()) # gives us an idea of the porportions we will see between the genders
print(clean_table['gender'].value_counts(normalize=True))
sns.catplot(data = clean_table, x = 'gender',  kind = 'count')

# Question 2

clean_table['age'] = clean_table['year'] - clean_table['born']
clean_table['under_30'] = clean_table['age'] < 30
clean_table['under_30'] = clean_table['under_30'].astype("Int64")

#clean_table.info()
#clean_table.head(10)

print(clean_table['under_30'].value_counts())
print(clean_table['under_30'].value_counts(normalize = True))

sns.relplot(data = clean_table, x = 'year', y = 'age', hue = 'under_30')
sns.catplot(data = clean_table, x = 'gender', y = 'age', hue = 'under_30', kind = 'swarm')

# Question 3