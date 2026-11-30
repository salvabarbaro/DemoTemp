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
