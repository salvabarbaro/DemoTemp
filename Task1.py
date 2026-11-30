#import sys, site
#print("exe:", sys.executable)
#print("version:", sys.version)
#print("user site:", site.getusersitepackages())
#print("sys.path:")
#for p in sys.path:
#    print("  ", p)
import wbdata
import eurostat
import pandas as pd
from datetime import datetime
import matplotlib.pyplot as plt
import statsmodels.formula.api as smf

indicator = {"BX.KLT.DINV.WD.GD.ZS": "FDI"}
countries = ["DEU", "ITA", "FRA"]
data_date = (datetime(2015, 1, 1), datetime(2026, 12, 31))

fdi = wbdata.get_dataframe(
    indicator,
    country=countries,
    date=data_date
)
fdi.head()

fdi = fdi.reset_index()
#df["year"] = df["date"].dt.year

fdi_wide = fdi.pivot(index="date", columns="country", values="FDI")

# Plot directly
fdi_wide.plot()
#plt.xlabel("Year")
#plt.ylabel("FDI (% of GDP)")
#plt.title("FDI over time")
#plt.grid()
plt.show()
#################################################################################
gdp = eurostat.get_data_df("nama_10_gdp")
gdp.head()
gdp = gdp[
    (gdp["geo\\TIME_PERIOD"].isin(["DE", "IT", "FR"])) &
    (gdp["na_item"] == "B1GQ") &
    (gdp["unit"] == "CLV_I10")
]
gdp.head()
gdp = gdp.melt(
    id_vars=["geo\\TIME_PERIOD", "na_item", "unit"],
    var_name="year",
    value_name="gdp"
)
gdp = gdp.rename(columns={"geo\\TIME_PERIOD": "geo"})
gdp = gdp[gdp["year"].str.fullmatch(r"\d{4}", na=False)]   # this is because some year items are "freq"
gdp["year"] = gdp["year"].astype(int)
gdp.head()
#### unemployment
unemp = eurostat.get_data_df("une_rt_a")

# Filter
unemp = unemp[
    (unemp["geo\\TIME_PERIOD"].isin(["DE", "IT", "FR"])) &
    (unemp["age"] == "Y20-64") &
    (unemp["unit"] == "PC_POP") &
    (unemp["sex"] == "T")
]

# Reshape
unemp = unemp.melt(
    id_vars=["geo\\TIME_PERIOD", "age", "unit", "sex"],
    var_name="year",
    value_name="unemp"
)
unemp.head()
# Clean
unemp = unemp.rename(columns={"geo\\TIME_PERIOD": "geo"})
unemp = unemp[unemp["year"].str.fullmatch(r"\d{4}", na=False)]   # this is because some year items are "freq"
unemp["year"] = unemp["year"].astype(int)
unemp.head()

df = pd.merge(gdp, unemp, on=["geo", "year"], how = "inner")
print(df.head())
print(fdi.head())
## recode country to geo
fdi["geo"] = fdi["country"].replace({
    "Germany": "DE",
    "Italy": "IT",
    "France": "FR"
})
fdi = fdi.rename(columns={"date": "year"})
fdi["year"] = fdi["year"].astype(int)
fdi = fdi[["geo", "year", "FDI"]]   # select
## merge
df_merged = pd.merge(fdi, df, on=["geo", "year"], how="left")
print(df_merged.head())
##################################################################
## 1. Convert values to numeric:
cols = ["FDI", "gdp", "unemp"]
df_merged[cols] = df_merged[cols].apply(
    pd.to_numeric, errors="coerce"
)
df_merged = df_merged.dropna(subset=cols)
#model = smf.ols("FDI ~ gdp + unemp", data=df_merged).fit()   ## without clustered SE
#print(model.summary())
model = smf.ols(
    "FDI ~ gdp + unemp",
    data=df_merged
).fit(
    cov_type="cluster",
    cov_kwds={"groups": df_merged["geo"]}
)
print(model.summary())
###
### alternative: use robust cluster (HC1~Stata)
model = smf.ols(
    "FDI ~ gdp + unemp + C(geo) + C(year)",
    data=df_merged
).fit(cov_type="HC1")
print(model.summary())

table = pd.DataFrame({
    "coef": model.params,
    "se": model.bse,
    "p": model.pvalues
})

table
