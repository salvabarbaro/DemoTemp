clear all
set more off
global projdir "U:\Teaching"
cd "$projdir\Stata vs R"
capture log close
use caschool.dta, clear
log using "Stata_Test_Output.smcl", replace

gen Dhiel = el_pct >= 10 // Distrikten mit vielen Nicht-Muttersprachlern
gen avginc2 = avginc^2 // District average income
gen avginc3 = avginc^3

***** Regressionen *****
reg testscr str avginc avginc2 avginc3, robust
