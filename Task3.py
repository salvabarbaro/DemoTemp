import pandas as pd
import statsmodels.formula.api as smf
#from statsmodels.iolib.summary2 import summary_col
from scipy import stats
import numpy as np
from stargazer.stargazer import Stargazer
import matplotlib.pyplot as plt

caschool_df = pd.read_stata("DATA/caschool.dta")
print(caschool_df.head())
#
caschool_df["Dhiel"]   = (caschool_df["el_pct"] >= 10).astype(int)
caschool_df["avginc2"] = caschool_df["avginc"] ** 2
caschool_df["avginc3"] = caschool_df["avginc"] ** 3
#
reg1 = smf.ols("testscr ~ str + avginc + avginc2 + avginc3", data=caschool_df).fit(cov_type="HC1")
print(reg1.summary())
## Wald test three variables
waldtest1 = reg1.f_test("avginc = 0, avginc2 = 0, avginc3 = 0")
print(waldtest1)
waldtest2 = reg1.f_test("avginc2 = 0, avginc3 = 0")
print(waldtest2)
###################################################################
# Regression 2 and regression 3
reg2 = smf.ols("testscr ~ str + avginc + avginc2 + avginc3", data=caschool_df).fit(cov_type="HC1")
reg3 = smf.ols("testscr ~ str + avginc + avginc2 + avginc3",
    data=caschool_df[caschool_df["teachers"] < 1000]).fit(cov_type="HC1")

reg2.summary()
reg3.summary()
## stargazer alternative:
stgz = Stargazer([reg1, reg2, reg3])
stgz
#open('regs123.html', 'w').write(stgz.render_html())
#############################################################################
caschool_df[["str", "avginc"]].describe()
#############################################################################
caschool_df["gr_span"].value_counts(normalize=True)
#############################################################################
## correlation test
df_corr = caschool_df[["str", "avginc"]].dropna()  ## make 2-column panda
res = stats.pearsonr(df_corr["str"], df_corr["avginc"])
print("Correlation:", res.statistic)
print("p-value:", res.pvalue)
print("95% CI:", res.confidence_interval(confidence_level=0.95))
# t-test (one sample)
ostt = stats.ttest_1samp(caschool_df["str"].dropna(), popmean=20)
print("t-statistic:", ostt.statistic)
print("p-value:", ostt.pvalue)
print("95% CI:", ostt.confidence_interval())
# Welch two sample t-test
df_tt = caschool_df[["avginc", "Dhiel"]].dropna()  ## two column panda
g0 = df_tt[df_tt["Dhiel"] == 0]["avginc"]  # split into 2 groups
g1 = df_tt[df_tt["Dhiel"] == 1]["avginc"]
# Welch t-test (var.equal = FALSE)
wtt = stats.ttest_ind(g0, g1, equal_var=False)
print("t-statistic:", wtt.statistic)
print("p-value:", wtt.pvalue)
print("95% CI:", wtt.confidence_interval())
### Elasticity model
caschool_df["lnavginc"]  = np.log(caschool_df["avginc"])
caschool_df["lntestscr"] = np.log(caschool_df["testscr"])
reg_log = smf.ols("lntestscr ~ lnavginc", data = caschool_df).fit(cov_type="HC1")
reg_log.summary()
###################################################################################
## Interaction model
reg_int = smf.ols("testscr ~ str * Dhiel", data=caschool_df).fit(cov_type="HC1")
print(reg_int.summary())
# wald test
reg_int.f_test("str = 0, str:Dhiel = 0")
########################################################################################################
### Split sample regressions
reg_ss1 = smf.ols("testscr ~ str", data=caschool_df[caschool_df["Dhiel"] == 0]).fit(cov_type="HC1")
reg_ss2 = smf.ols("testscr ~ str", data=caschool_df[caschool_df["Dhiel"] == 1]).fit(cov_type="HC1")
print(reg_ss1.summary())
print(reg_ss2.summary())
#######################################################################################################
## The final plot of the quadratic regression
reg_quad = smf.ols("testscr ~ avginc + avginc2", data=caschool_df).fit(cov_type="HC1")
reg_lin = smf.ols("testscr ~ avginc", data=caschool_df).fit(cov_type="HC1")
## mutate new columns
caschool_df["testscrfit1"] = reg_lin.predict(caschool_df)
caschool_df["testscrfit2"] = reg_quad.predict(caschool_df)
## prepare plot.data
df_plot = caschool_df.sort_values("avginc").copy()
plt.close("all")  ## clean up
plt.scatter(df_plot["avginc"], df_plot["testscr"], label="testscr", color="red")
plt.plot(df_plot["avginc"], df_plot["testscrfit1"], label="Linear fit", color = "purple")
plt.plot(df_plot["avginc"], df_plot["testscrfit2"], label="Quadratic fit")
plt.xlabel("district avg income (in $1000's)")
plt.ylabel("avg test score")
plt.title("Scatterplot with linear and quadratic fit")
plt.legend()
plt.show()
