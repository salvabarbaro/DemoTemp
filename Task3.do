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
test avginc avginc2 avginc3
test avginc2 avginc3
reg testscr str avginc avginc2 avginc3, cluster(county)
reg testscr str avginc avginc2 avginc3 if teachers < 1000, robust

***** Deskriptiven *****
* Beschreibung der Variablen str & avginc
d str avginc
sum str avginc
sum str avginc, detail
* Daten anzeigen mit "br str avginc"
br str avginc

cor str avginc // Korrelationen
tab gr_span
tab Dhiel gr_span, row expected chi2


***** t-Tests *****
ttest str == 20 // ttest, 1 Mittelwert
ttest avginc, by(Dhiel) unequal // ttest, zwei Mittelwerte, ungleiche Varianzen (Testet, ob Einkommen in Distrikten mit kleineren vs größeren Klassen unterschiedlich ist.)



** X und Y in Logs (Log-Log-Modell: Elastizität)
gen lnavginc = ln(avginc)
gen lntestscr = ln(testscr)
reg lntestscr lnavginc, robust

*** Modelle mit Interaktionstermen
** Interaktion zwischen Dummy und stetiger Variable
gen strDhiel = str*Dhiel
reg testscr str Dhiel strDhiel, robust

test str strDhiel // Effekt von Klassengröße

* Modell separat geschätzt für Distrikten ohne / mit einem hohen Anteil an Nicht-Muttersprachlern.
reg testscr str if Dhiel == 0, robust
reg testscr str if Dhiel == 1, robust


*** Einfache Grafik mit Scatterplot, linearem und quadratischem Fit
reg testscr avginc avginc2, robust
predict testscrfit2
sort avginc 	/* Sortierung der Daten, erforderlich für folgende Graphik*/
twoway (scatter testscr avginc) (lfit testscr avginc) (line testscrfit2 avginc) 


log close
translate "Stata_Test_Output.smcl" "Stata_Test_Output.pdf", replace
exit