import pydytuesday
import pandas as pd

pydytuesday.get_date('2026-12-15')

dataset = pd.read_csv('clean_table.csv')

dataset

print(dataset.head())
print(dataset.info())
print(dataset.describe())

pd.set_option('display.max_columns', None) 