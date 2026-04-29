/*
update all

* (Ré)installer les dépendances clés
ssc install moremata, replace
ssc install ftools, replace
ssc install reghdfe, replace
ssc install ivreg2, replace
ssc install ranktest, replace
ssc install boottest, replace
ssc install ivreghdfe, replace
ssc install ritest
ssc install did_multiplegt, replace

* Vérifier
which ivreghdfe
which reghdfe
which ivreg2
*/


global FIN "C:\Users\richm\Desktop\Ongoing-Research-"


use "$FIN\Kyoto_data.dta", clear 

xtset isocode year


	
	
gen lndeath = log(deaths_total +1)
gen deathPop= (deaths_total/PopulationUN)*10000
	
ebct  lnGDPpc ln_pop_density WDI_pop_growth ln_nat_res_rents WDI_forest_land WDI_gini WDI_armed_share_lf corr_publicsector dem_liberal protests, treatvar(deathPop)



* === Define global for variable labels (short & English) ===
global varlabels ///
    SinhGap_To_targetKyotoEdgar  "Emission gap (sinh)" ///
    Conf_UCDP                    "Conflict (UCDP)" ///
    lnGDPpc                      "GDP per capita (log)" ///
    lnGDPpc2                     "(GDP per capita)^2 (log)" ///
    lnTrade                      "Trade openness (log)" ///
    ln_FDI                       "FDI inflows (log)" ///
    IndMVAcosGDP                 "Industry VA (\% GDP)" ///
    wdi_urban_pop                "Urban pop. (\%)" ///
    ln_pop_density               "Pop. density (log)" ///
    WDI_pop_growth               "Pop. growth (\%)" ///
    WDI_gini                     "Gini index" ///
    corr_embezz_exec             "Exec. corruption" ///
    WDI_forest_land              "Forest area (\%)" ///
    ln_nat_res_rents             "Nat. res. rents (log)"





****************
* Table 1 Column 1
****************
reghdfe SinhGap_To_targetKyotoEdgar Conf_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents   [pw=eb_WUCDP] if year <2015  , absorb(isocode year) vce(robust)
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MPkyo 
esttab MPkyo using "$FIN\Table\MPkyo.tex", replace se label star(* 0.10 ** 0.05 *** 0.01) b(%9.3f) se(%9.3f) booktabs varlabels($varlabels) ///
    stats(N  r2_a CountryFE YearFE, ///
          labels("Observations"  "Adj.R^2" "Country FE" "Year FE"))



****************
* Table 2 Column 1 : relative measure of climate performance
****************
reghdfe Gap_To_targetKyotoEdgarPercent Conf_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents   [pw=eb_WUCDP] if year <2015  , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MR1kyo 


esttab MR1kyo using "$FIN\Table\MR1kyo.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(Conf_UCDP) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes



	


********************************
*** Dynamic treatment effect ***
********************************


**** de Chaisemartin and D'Haultfoeuille (2024a).*****

did_multiplegt_dyn	SinhGap_To_targetKyotoEdgar isocode year Conf_UCDP if year < 2015, placebo(3) effects_equal("all")  cluster(isocode) 


did_multiplegt_dyn	SinhGap_To_targetKyotoEdgar isocode year Conf_UCDP if year < 2015, placebo(3) effects(3)  cluster(isocode) 
	
	


************************
** Dynamic specification
************************

* GMM 	  
xtabond2 SinhGap_To_targetKyotoEdgar L.SinhGap_To_targetKyotoEdgar ///
    Conf_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP ///
    wdi_urban_pop ln_pop_density WDI_pop_growth WDI_gini ///
    D.corr_embezz_exec D.WDI_forest_land ln_nat_res_rents i.year ///
    if year > 2014 , ///
    gmm(L1.SinhGap_To_targetKyotoEdgar Conf_UCDP  ln_pop_density wdi_urban_pop ln_nat_res_rents WDI_forest_land, collapse lag(2 1)) ///
    ivstyle( ED  lnGDPpc lnGDPpc2 lnTrade  ln_FDI IndMVAcosGDP ///
               WDI_pop_growth WDI_gini ///
            corr_embezz_exec   i.year, equation(level)) twostep  

			
	
eststo GMMkyo
estadd local Controls "Yes"
	  
esttab GMMkyo using "$FIN\Table\GMMkyo.tex", replace se b(3) se(3) ///
keep(L.SinhGap_To_targetKyotoEdgar Conf_UCDP) ///
stats(N  N_g k_inst ar1p ar2p hansenp Controls, ///
labels("Observations"  "Number of groups" "Nb. Instruments" "AR(1) p-val" "AR(2) p-val" "Hansen p-val" "Controls")) ///
title("System GMM results: Key coefficients") ///
mtitle("") label nogaps compress







*---------------------------------------------*
* Local Projections with reghdfe (panel)      *
* Y = SinhGap_To_targetKyotoEdgar             *
* Shock = Conf_UCDP                           *
*---------------------------------------------*

* 0. Prérequis (si pas déjà fait)
* ssc install reghdfe, replace
* ssc install ftools, replace
* ftools, compile
/*
* 1. Définir l'horizon maximal (en années)
local H = 6   // horizons 0 à 6

* 2. Créer les variables dépendantes décalées Y_{t+h}
forvalues h = 0/`H' {
    capture drop Y_`h'
    gen Y_`h' = F`h'.SinhGap_To_targetKyotoEdgar
}

* 3. Créer un fichier temporaire pour stocker les résultats des coefficients
tempname handle
capture postclose `handle'
postfile `handle' str5 horizon double b double se using lp_results, replace

* 4. Boucle d'estimation pour chaque horizon h
forvalues h = 0/`H' {

    di "-------------------------------------"
    di " Estimation pour l'horizon h = `h' "
    di "-------------------------------------"

    reghdfe Y_`h' ///
        Conf_UCDP ///
        lnGDPpc ln_pop_density WDI_pop_growth WDI_gini ///
        corr_embezz_exec WDI_forest_land ln_nat_res_rents ///
        [pw = eb_WUCDP] if year > 2014, ///
        absorb(isocode year) vce(cluster isocode)

    * Extraire le coefficient et l'écart-type de Conf_UCDP
    matrix M = e(b)
    scalar beta_h = M[1,"Conf_UCDP"]
    scalar se_h   = _se[Conf_UCDP]

    * Poster dans le fichier de résultats  (⚠ ajouter les parenthèses)
    post `handle' ("`h'") (beta_h) (se_h)
}

postclose `handle'

* 5. Charger les résultats et construire les intervalles de confiance
use lp_results, clear
destring horizon, replace
gen ub = b + 1.96*se
gen lb = b - 1.96*se

* 6. Tracer l'IRF (effet dynamique du conflit sur la performance climatique)
twoway ///
    (rarea ub lb horizon, color(gs12)) ///
    (line b horizon, lwidth(medthick)), ///
    yline(0, lpattern(dash)) ///
    xtitle("Horizon (years)") ///
    ytitle("Effect of conflict on climate performance") ///
    title("Local Projections IRF – Conflict (UCDP) → Kyoto Gap") ///
    legend(off)
*/



**************
* Placebo test 
**************
* Fake Teatement 

preserve
keep if year < 2015

* Pays jamais traités
by isocode: egen ever_treat = max(Conf_UCDP)
gen Conf_fake = 0
replace Conf_fake = (runiform()<0.10) if ever_treat==0  // 10% de faux traités

* Poids EB pour ce faux traitement
ebalance Conf_fake lnGDPpc ln_pop_density WDI_pop_growth ln_nat_res_rents WDI_forest_land WDI_gini corr_embezz_exec wdi_urban_pop lnTrade ln_FDI IndMVAcosGDP lnGDPpc lnGDPpc2, generate(w_eb_fake) tolerance(1e-8)

* Régression placebo
reghdfe SinhGap_To_targetKyotoEdgar ///
        Conf_fake lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP ///
        wdi_urban_pop ln_pop_density WDI_pop_growth WDI_gini ///
        corr_embezz_exec WDI_forest_land ln_nat_res_rents ///
        [pw=w_eb_fake], absorb(isocode year) vce(cluster isocode)
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"

eststo placebo_fake

esttab placebo_fake using "$FIN\Table\MR2kyo.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(Conf_fake) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes
restore













*******************
* Table 3 Column 1
*******************




*******************
* Table 4 Column 1
*******************


***********************
* Conflict intensity 
**********************

*NB deaths 
reghdfe SinhGap_To_targetKyotoEdgar deathPop lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents   [pw=_weight] if year <2015  , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MH1kyo 
esttab MH1kyo using "$FIN\Table\MH1kyo.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(deathPop) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes


*NB Conf  
ebct  lnGDPpc ln_pop_density WDI_pop_growth ln_nat_res_rents WDI_forest_land WDI_gini WDI_armed_share_lf corr_publicsector dem_liberal protests, treatvar(NBConf)
rename _weight weight_NBconf

reghdfe SinhGap_To_targetKyotoEdgar NBConf lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents   [pw=weight_NBconf] if year <2015  , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MH1kyoNB 
esttab MH1kyoNB using "$FIN\Table\MH1kyoNB.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(NBConf) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes





******************
* Type of Conflict
*******************


* Intra conflict 


reghdfe SinhGap_To_targetKyotoEdgar conf_intra_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents   [pw=eb_WUCDP_Intra] if year <2015  , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MH2kyoint 

esttab MH2kyoint using "$FIN\Table\MH2kyoint.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(conf_intra_UCDP) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes


* Inter conflict 
reghdfe SinhGap_To_targetKyotoEdgar conf_inter_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents   [pw=eb_WUCDP_inter] if year <2015  , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MH2kyointer 


esttab MH2kyointer using "$FIN\Table\MH2kyointer.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(conf_inter_UCDP) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes


* Non State Conflict 


reghdfe SinhGap_To_targetKyotoEdgar conf_nonstate_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents   [pw=eb_WUCDP_NS] if year <2015  , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MH2kyoNS 


esttab MH2kyoNS using "$FIN\Table\MH2kyoNS.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(conf_nonstate_UCDP) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes




 
	
ttest env_expend if year <2015 , by(Conf_UCDP)
bysort isocode: egen ever_conflict = max(Conf_UCDP)
summarize env_expend if year < 2015 & ever_conflict == 0 

ttest MilSpend_govspendshare if year < 2015 , by(Conf_UCDP)
summarize MilSpend_govspendshare if year < 2015 & ever_conflict == 0

/*
IRENA_REGEN lnIRENA_REGEN
IRENA_REGEN lnwdi_renew_energy 



conf_intra_UCDP conf_inter_UCDP conf_nonstate_UCDP
******************
 ******Chanels ****
 ******************
 foreach v in wdi_fossil_energy IRENA_REGEN  wdi_renew_energy env_expend MilSpend_gdpshare {
 	egen mean_`v'=mean(`v')
	replace `v'=mean_`v' if missing(`v')
	gen ln`v'=log(`v'+1)
	drop mean_`v'
 }
 
 
 ttest wdi_fossil_energy IRENA_REGEN lnwdi_renew_energy env_expend, by(Conf_UCDP)
 
ebct  lnGDPpc ln_pop_density WDI_pop_growth ln_nat_res_rents WDI_forest_land WDI_gini WDI_armed_share_lf corr_publicsector dem_liberal protests, treatvar(lnwdi_renew_energy)
rename _weight weightRE
drop weightRE
 

 ***Energy transition*  
 
ebct  lnGDPpc ln_pop_density WDI_pop_growth ln_nat_res_rents WDI_forest_land WDI_gini WDI_armed_share_lf corr_publicsector dem_liberal protests IRENA_REGEN, treatvar(conf_intra_UCDP)
rename _weight weightConfRE
ebct  lnGDPpc ln_pop_density WDI_pop_growth ln_nat_res_rents WDI_forest_land WDI_gini WDI_armed_share_lf corr_publicsector dem_liberal protests NBConf  , treatvar(lnwdi_renew_energy)
rename _weight weightRE




 *** Effect of conflict on RE consumption
reghdfe lnwdi_renew_energy Conf_UCDP  lnGDPpc lnGDPpc2 lnTrade ln_FDI  IndMVAcosGDP wdi_urban_pop ln_pop_density  WDI_gini corr_embezz_exec WDI_forest_land  [pw=weightConfRE]    if year > 2015   , absorb(isocode year) 
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MCkyoRE1 

esttab MCkyoRE1 using "$FIN\Table\MCkyoRE1.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(Conf_UCDP) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes


 *** Effect of RE consumption on second NDCS Gap
reghdfe SinhGap_To_targetKyotoEdgar lnwdi_renew_energy lnGDPpc lnGDPpc2 lnTrade ln_FDI  IndMVAcosGDP wdi_urban_pop ln_pop_density  WDI_gini corr_embezz_exec WDI_forest_land    [pw=weightRE] if year > 2015   , absorb( isocode year)  vce(cluster  year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MCkyoRE2
 
esttab MCkyoRE2 using "$FIN\Table\MCkyoRE2.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(lnwdi_renew_energy) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes
 
 
 
 

 
 *********************************
 ***Environnemental expenditure 
 *******************************


reghdfe SinhGap_To_targetKyotoEdgar Conf_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents lnenv_expend  [pw=eb_WUCDP] if year <2015  , absorb(isocode year) vce(robust)
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MCkyoEnv 

esttab MCkyoEnv using "$FIN\Table\MCkyoEnv.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(Conf_UCDP) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes
 */



**********************
 * Attenuation factors 
 **********************
 egen meanWDI_tax_gdp=mean(WDI_tax_gdp) 
 replace WDI_tax_gdp= meanWDI_tax_gdp if missing(WDI_tax_gdp)
 gen lntax=log(WDI_tax_gdp)
*drop ConFisc
 gen ConFisc = Conf_UCDP*lntax
 
 reghdfe SinhGap_To_targetKyotoEdgar ConFisc  lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents    [pw=eb_WUCDP] if year < 2015  , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MAtkyo
	
esttab MAtkyo using "$FIN\Table\MAtkyo.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(ConFisc) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes 
	
	
***** Innovation*****

br iso3 year WDI_patent_res
bysort iso3 : egen meanPatent=mean(WDI_patent_res)
replace WDI_patent_res = meanPatent if missing(WDI_patent_res)
gen lnPat=log(WDI_patent_res + 1)
gen Conf_Pat = Conf_UCDP*lnPat


reghdfe SinhGap_To_targetKyotoEdgar Conf_Pat  lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents    [pw=eb_WUCDP] if year < 2015  , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MAtkyoPatent


esttab MAtkyoPatent using "$FIN\Table\MAtkyoPatent.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(Conf_Pat) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes 


*** Double attenuation factors****

gen conf_fisc_Pat= Conf_Pat*lntax


reghdfe SinhGap_To_targetKyotoEdgar conf_fisc_Pat  lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents    [pw=eb_WUCDP] if year < 2015  , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MAtkyo_FiscPatent



	
esttab MAtkyo_FiscPatent using "$FIN\Table\MAtkyo_FiscPatent.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(conf_fisc_Pat) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes 
	

	
	
	
	


drop _merge
***** Global contrefactual analysis ******
* Merge propre (éviter m:m si possible : idéalement 1:1)
merge 1:1 iso3 year using "$FIN\Edgar2025.dta"
drop if _merge == 2    // on garde seulement les observations présentes dans ta base principale
drop _merge

* Régression principale
reghdfe SinhGap_To_targetKyotoEdgar ///
    Conf_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP ///
    wdi_urban_pop ln_pop_density WDI_pop_growth WDI_gini ///
    corr_embezz_exec WDI_forest_land ln_nat_res_rents ///
    [pw = eb_WUCDP] if year < 2015, absorb(isocode year) vce(robust)

* Coefficient de conflit
scalar beta = _b[Conf_UCDP]
display "Effet marginal d'un conflit sur le gap : " beta

preserve
    * On travaille uniquement sur l'échantillon effectivement utilisé dans la régression
    keep if e(sample)

    * Vérifie bien que le nom est celui-ci (sinon adapte) :
    * Global_Emissions Share_Global Share_Global_pct

    * Gain sur le gap (en unité du gap) pour chaque pays-année si absence de conflits
    gen double dGap_it =  beta * Conf_UCDP

    * Contribution pondérée par la part dans les émissions mondiales
    gen double dGap_weighted_it = dGap_it * Share_Global

    * Indicateur pays-année avec au moins un conflit
    gen byte conflict = Conf_UCDP > 0

    * Agrégation par année : décomposition conflit / non-conflit
    collapse ///
        (sum) dGap_world     = dGap_weighted_it ///
        (sum) dGap_conflict  = dGap_weighted_it if conflict == 1, ///
        by(year)

    * Si certaines années n'ont pas de conflits, dGap_conflict sera manquant -> on met 0
    replace dGap_conflict = 0 if missing(dGap_conflict)

    * Contribution des pays sans conflit (par construction, souvent ≈ 0)
    gen double dGap_noconflict = dGap_world - dGap_conflict

    * ----------------------------
    * 1) GRAPHIQUE annuel
    * ----------------------------
    twoway ///
    (line dGap_conflict   year, lpattern(solid)          lwidth(medthick)) ///
    (line dGap_noconflict year, lpattern(dash)           lwidth(medthick)) ///
    (line dGap_world      year, lpattern(shortdash_dot)  lwidth(medthin)) ///
    , ///
    yline(0, lpattern(dotted)) ///
    legend(order(1 "Conflict-affected countries" ///
                 2 "Non-conflict countries" ///
                 3 "Global total") ///
           position(2) ring(0) col(1)) ///
    xtitle("Year") ///
    ytitle("Annual loss in climate performance (KtCO2eq)") ///
    title("")


    * Si tu veux sauvegarder le graphique :
    * graph export "Global_loss_conflict_vs_noconflict.png", replace

    * ----------------------------
    * 2) TABLEAU annuel
    * ----------------------------
    list year dGap_conflict dGap_noconflict dGap_world, sepby(year) noobs

    * Si tu veux une version .tex :
    * estpost tabstat dGap_conflict dGap_noconflict dGap_world, ///
    *     by(year) stats(mean sum)
    * esttab using "Table_Global_Loss_byYear.tex", replace

    * ----------------------------
    * 3) Perte globale cumulée sur toute la période
    * ----------------------------
    quietly summarize dGap_world
    scalar global_loss_world = r(sum)

    quietly summarize dGap_conflict
    scalar global_loss_conflict = r(sum)

    quietly summarize dGap_noconflict
    scalar global_loss_noconflict = r(sum)

    display "Perte globale cumulée (monde, toutes années) : " global_loss_world
    display "Perte cumulée imputable aux pays en conflit   : " global_loss_conflict
    display "Perte cumulée imputable aux pays sans conflit : " global_loss_noconflict

restore







use "$FIN\First002.dta", clear 


xtset isocode year




* === Define global for variable labels (short & English) ===
global varlabels ///
    SinhGap_To_targetKyotoEdgar  "Emission gap (sinh)" ///
    Conf_UCDP                    "Conflict (UCDP)" ///
    lnGDPpc                      "GDP per capita (log)" ///
    lnGDPpc2                     "(GDP per capita)^2 (log)" ///
    lnTrade                      "Trade openness (log)" ///
    ln_FDI                       "FDI inflows (log)" ///
    IndMVAcosGDP                 "Industry VA (\% GDP)" ///
    wdi_urban_pop                "Urban pop. (\%)" ///
    ln_pop_density               "Pop. density (log)" ///
    WDI_pop_growth               "Pop. growth (\%)" ///
    WDI_gini                     "Gini index" ///
    corr_embezz_exec             "Exec. corruption" ///
    WDI_forest_land              "Forest area (\%)" ///
    ln_nat_res_rents             "Nat. res. rents (log)"


ebalance Conf_UCDP ///
    lnGDPpc ln_pop_density  WDI_pop_growth ///
    ln_nat_res_rents WDI_forest_land WDI_gini WDI_armed_share_lf ///
    corr_publicsector dem_liberal protests, generate(eb_WUCDPAt) tolerance(1e-5) 





reghdfe SinhGAP_FIRSTEdgar Conf_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents   [pw=eb_WUCDP] if year > 2014  , absorb(isocode year) 
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MPPAF 

esttab MPPAF using "$FIN\Table\MPPAF.tex", replace se label star(* 0.10 ** 0.05 *** 0.01) b(%9.3f) se(%9.3f) booktabs varlabels($varlabels) ///
    stats(N  r2_a CountryFE YearFE, ///
          labels("Observations"  "Adj.R^2" "Country FE" "Year FE"))

reghdfe GAP_FIRSTEdgarPERCENT Conf_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents   [pw=eb_WUCDP] if year > 2014   , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MR1PAF 
esttab MR1PAF using "$FIN\Table\MR1PAF.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(Conf_UCDP) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes
	
	
	
	
	
	
	
	
******************************************************************************
*** Dynamic treatment effect : de Chaisemartin and D'Haultfoeuille (2024a) ***
******************************************************************************


did_multiplegt_dyn	SinhGAP_FIRSTEdgar isocode year Conf_UCDP if year > 2014, placebo(3) effects(3)  cluster(isocode) 


	
	
	
	
	
	
	
	
	
	
	
	
	
	
	




*******************
* Table 3 Column 2 Dynamic specification with system GMM 
*******************

* GMM 	  
xtabond2 SinhGAP_FIRSTEdgar L.SinhGAP_FIRSTEdgar ///
    Conf_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP ///
    wdi_urban_pop ln_pop_density WDI_pop_growth WDI_gini ///
    D.corr_embezz_exec D.WDI_forest_land ln_nat_res_rents i.year ///
    if year > 2014 , ///
    gmm(L2.SinhGAP_FIRSTEdgar Conf_UCDP  ln_pop_density wdi_urban_pop ln_nat_res_rents WDI_forest_land, collapse lag(2 1)) ///
    ivstyle( ED  lnGDPpc lnGDPpc2 lnTrade  ln_FDI IndMVAcosGDP ///
               WDI_pop_growth WDI_gini ///
            corr_embezz_exec   i.year, equation(level)) twostep  
		
estadd local Controls "Yes"
eststo GMMPAF	  
esttab  GMMPAF using "$FIN\Table\GMMPAF.tex", replace se b(3) se(3) ///
keep(L.SinhGAP_FIRSTEdgar Conf_UCDP) ///
stats(N  N_g k_inst ar1p ar2p hansenp Controls, ///
labels("Observations"  "Number of groups" "Nb. Instruments" "AR(1) p-val" "AR(2) p-val" "Hansen p-val" "Controls")) ///
title("System GMM results: Key coefficients") ///
mtitle("") label nogaps compress















			




**************
* Placebo test 
**************



* Fake Teatement 

preserve
keep if year > 2014

* Pays jamais traités
by isocode: egen ever_treat = max(Conf_UCDP)
gen Conf_fake = 0
replace Conf_fake = (runiform()<0.10) if ever_treat==0  // 10% de faux traités

* Poids EB pour ce faux traitement
ebalance Conf_fake lnGDPpc ln_pop_density WDI_pop_growth ln_nat_res_rents WDI_forest_land WDI_gini corr_embezz_exec wdi_urban_pop lnTrade ln_FDI IndMVAcosGDP lnGDPpc lnGDPpc2, generate(w_eb_fake) tolerance(1e-8)

* Régression placebo
reghdfe SinhGAP_FIRSTEdgar ///
        Conf_fake lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP ///
        wdi_urban_pop ln_pop_density WDI_pop_growth WDI_gini ///
        corr_embezz_exec WDI_forest_land ln_nat_res_rents ///
        [pw=w_eb_fake], absorb(isocode year) vce(cluster isocode)
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo placebo_fake

esttab placebo_fake using "$FIN\Table\MR2PAF.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(Conf_fake) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes
restore


replace Target_type_First_NDC = subinstr(Target_type_Second_NDC, "�", "", .)

*** Exclusion of Countries declaring carbon intensity target 

reghdfe SinhGAP_FIRSTEdgar Conf_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents   [pw=eb_WUCDP] if year > 2014 &  Target_type_First_NDC =="GHGtarget" & iso3!="USA", absorb(isocode year)
estadd local Controls "Yes" 
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MR3PAF 

esttab MR3PAF using "$FIN\Table\MR3PAF.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(Conf_UCDP) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes














*drop deathPop _weight lndeathPop	
gen deathPop = (deaths_total/PopulationUN)*100
gen lnNBConf =log(NBConf + 1)
 
ebct  lnGDPpc ln_pop_density WDI_pop_growth ln_nat_res_rents WDI_forest_land WDI_gini WDI_armed_share_lf corr_publicsector dem_liberal protests, treatvar(deathPop)
rename _weight weight_deaths

*NB deaths 
reghdfe SinhGAP_FIRSTEdgar deathPop lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land    [pw=weight_deaths] if year > 2014   , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MH1PAF
esttab MH1PAF using "$FIN\Table\MH1PAF.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(deathPop) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes


*NB Conf 
ebct  lnGDPpc ln_pop_density WDI_pop_growth ln_nat_res_rents WDI_forest_land WDI_gini WDI_armed_share_lf corr_publicsector dem_liberal protests, treatvar(NBConf)
rename _weight weight_NBconf

reghdfe SinhGAP_FIRSTEdgar NBConf lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land    [pw=weight_NBconf] if year > 2014   , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MH1PAFNB 



esttab MH1PAFNB using "$FIN\Table\MH1PAFNB.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(NBConf) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes







******************
* Type of Conflict
******************

* Intra Conflict 
reghdfe SinhGAP_FIRSTEdgar conf_intra_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land    [pw=eb_WUCDP_Intra] if year > 2014   , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MH2PAFint 

esttab MH2PAFint using "$FIN\Table\MH2PAFint.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(conf_intra_UCDP) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes


* Inter Conflict

reghdfe SinhGAP_FIRSTEdgar conf_inter_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land    [pw=eb_WUCDP_inter] if year > 2014   , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MH2PAFinter 

esttab MH2PAFinter using "$FIN\Table\MH2PAFinter.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(conf_inter_UCDP) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes



* Non state conflict 


reghdfe SinhGAP_FIRSTEdgar conf_nonstate_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land    [pw=eb_WUCDP_NS] if year > 2014   , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MH2PAFNS 

esttab MH2PAFNS using "$FIN\Table\MH2PAFNS.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(conf_nonstate_UCDP) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes



	
	
	
*****************
* Conditionality
*****************


*Unconditional Target 
 
reghdfe SinhGAP_FIRSTEdgarUncond Conf_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land     [pw=eb_WUCDP] if year > 2014   , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MH3PAFuncond

esttab MH3PAFuncond using "$FIN\Table\MH3PAFuncond.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(Conf_UCDP) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes

 
*Conditional Target 

reghdfe SinhGAP_FIRSTEdgarcond Conf_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_publicsector WDI_forest_land     [pw=eb_WUCDP] if year > 2014   , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MH3PAFcond 

esttab MH3PAFuncond using "$FIN\Table\MH3PAFcond.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(Conf_UCDP) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes

	
	
	

********************
* Development Level 
*******************


* Developed Countries 

reghdfe SinhGAP_FIRSTEdgar Conf_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land     [pw=eb_WUCDP] if Income==1 & year > 2014   , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MH4PAFhigh 

esttab MH4PAFhigh using "$FIN\Table\MH4PAFhigh.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(Conf_UCDP) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes





* Developing Countries 

reghdfe SinhGAP_FIRSTEdgar Conf_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land     [pw=eb_WUCDP] if Income==0 & year > 2014   , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MH4PAFlow 

esttab MH4PAFlow using "$FIN\Table\MH4PAFlow.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(Conf_UCDP) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes


reghdfe SinhGAP_FIRSTEdgar Conf_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land     [pw=eb_WUCDP] if Income==0 & year > 2014   , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MH4PAFlow 

esttab MH4PAFlow using "$FIN\Table\MH4PAFlow.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(Conf_UCDP) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes

 
 
 ******************
 ******Chanels ****
 ******************
 
ttest env_expend if year > 2014 , by(Conf_UCDP)
bysort isocode: egen ever_conflict = max(Conf_UCDP)
summarize env_expend if year > 2014 & ever_conflict == 0
 
 
 ttest MilSpend_govspendshare if year > 2014 , by(Conf_UCDP)
summarize MilSpend_govspendshare if year > 2014 & ever_conflict == 0
 
 
 
 
 
 
 foreach v in wdi_fossil_energy IRENA_REGEN  wdi_renew_energy env_expend MilSpend_gdpshare {
 	egen mean_`v'=mean(`v')
	replace `v'=mean_`v' if missing(`v')
	gen ln`v'=log(`v'+1)
	drop mean_`v'
 }
ebct  lnGDPpc ln_pop_density WDI_pop_growth ln_nat_res_rents WDI_forest_land WDI_gini WDI_armed_share_lf corr_publicsector dem_liberal protests, treatvar(lnwdi_renew_energy)
rename _weight weightRE

 

 
***Energy transition*  
 drop weightRE
ebct  lnGDPpc ln_pop_density WDI_pop_growth ln_nat_res_rents WDI_forest_land WDI_gini WDI_armed_share_lf corr_publicsector dem_liberal protests IRENA_REGEN, treatvar(conf_intra_UCDP)
rename _weight weightConfRE
ebct  lnGDPpc ln_pop_density WDI_pop_growth ln_nat_res_rents WDI_forest_land WDI_gini WDI_armed_share_lf corr_publicsector dem_liberal protests NBConf  , treatvar(lnwdi_renew_energy)
rename _weight weightRE


 *** Effect of conflict on RE consumption
reghdfe lnwdi_renew_energy Conf_UCDP  lnGDPpc lnGDPpc2 lnTrade ln_FDI  IndMVAcosGDP wdi_urban_pop ln_pop_density  WDI_gini corr_embezz_exec WDI_forest_land  [pw=weightConfRE]    if year > 2014   , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MCPAFRE1


esttab MCPAFRE1 using "$FIN\Table\MCPAFRE1.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(Conf_UCDP) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes



 *** Effect of RE consumption on First NDCS Gap
reghdfe SinhGAP_FIRSTEdgar lnwdi_renew_energy lnGDPpc lnGDPpc2 lnTrade ln_FDI  IndMVAcosGDP wdi_urban_pop ln_pop_density  WDI_gini corr_embezz_exec WDI_forest_land    [pw=weightRE] if year > 2014   , absorb(  year)  vce(cluster isocode year  ) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MCPAFRE2
 
 esttab MCPAFRE2 using "$FIN\Table\MCPAFRE2.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(lnwdi_renew_energy) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes
 
 
 
 
 
 
 
 
 *********************************
 ***Environnemental expenditure 
 *******************************


reghdfe SinhGAP_FIRSTEdgar Conf_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents lnenv_expend   [pw=eb_WUCDP] if year > 2014  , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MCPAFEnv 

esttab MCPAFEnv using "$FIN\Table\MCPAFEnv.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(Conf_UCDP) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes


reghdfe SinhGAP_FIRSTEdgar WDI_milex_gdp lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents    [pw=eb_WUCDP] if year > 2014  , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MCPAFEnv 
	
	

	

	
	
	
	
	
	
	
	
	
	
	
**********************
 * Attenuation factors 
 **********************

 * Fiscal Capacity 
 egen meanWDI_tax_gdp=mean(WDI_tax_gdp) 
 replace WDI_tax_gdp= meanWDI_tax_gdp if missing(WDI_tax_gdp)
 gen lntax=log(WDI_tax_gdp)
 gen ConFisc = Conf_UCDP*lntax
 
 reghdfe SinhGAP_FIRSTEdgar ConFisc   lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents    [pw=eb_WUCDP] if year > 2014  , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MAtPAF 
	

	
esttab MAtPAF using "$FIN\Table\MAtPAF.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(ConFisc) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes 
	

	


***** Innovation*****

br iso3 year WDI_patent_res
bysort iso3 : egen meanPatent=mean(WDI_patent_res)
replace WDI_patent_res = meanPatent if missing(WDI_patent_res)
gen lnPat=log(WDI_patent_res + 1)
gen Conf_Pat = Conf_UCDP*lnPat


reghdfe SinhGAP_FIRSTEdgar Conf_Pat  lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents    [pw=eb_WUCDP] if year > 2014   , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MAtPAFPatent


esttab MAtPAFPatent using "$FIN\Table\MAtPAFPatent.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(Conf_Pat) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes 


*** Double attenuation factors****

gen conf_fisc_Pat= Conf_Pat*lntax


reghdfe SinhGAP_FIRSTEdgar conf_fisc_Pat  lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents    [pw=eb_WUCDP] if year > 2014  , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MAtPAF_FiscPatent

	
esttab MAtPAF_FiscPatent using "$FIN\Table\MAtPAF_FiscPatent.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(conf_fisc_Pat) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes 
	
	
	
	
	
	
	
	
	
	

* ODA developping countries 
	
gen lnODA=log(wdi_oda_gni)

gen ConfODA= Conf_UCDP*wdi_oda_gni
		
reghdfe SinhGAP_FIRSTEdgar ConfODA  lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents    [pw=eb_WUCDP] if year  > 2014 & Income==0 , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MAtPAFODA 
	
esttab MAtPAFODA using "$FIN\Table\MAtPAFODA.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(ConfODA) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes 
	

*****Climate Finance******
drop _merge 
merge m:m iso3 year using "$FIN\Climate_Finance (2).dta"
drop if _merge==2
gen lnCF=log(Climate)
gen ConfCF=Conf_UCDP*lnCF


reghdfe SinhGAP_FIRSTEdgar ConfCF lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents lnenv_expend   [pw=eb_WUCDP] if year  > 2014 & Income==0 , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MAtPAFCF 


esttab MAtPAFCF using "$FIN\Table\MAtPAFCF.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(ConfCF) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes 

***** Mitigation finance***** 
 
gen lnMit= log(Mitigation) 
gen Conf_Mit=lnMit*Conf_UCDP

reghdfe SinhGAP_FIRSTEdgar Conf_Mit lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents lnenv_expend   [pw=eb_WUCDP] if year  > 2014 & Income==0 , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MAtPAFCFMit 


esttab MAtPAFCFMit using "$FIN\Table\MAtPAFCFMit.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(Conf_Mit) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes 
	
	
	
	
***** Adaptation finance***** 
 
gen lnAdap= log(Adaptation) 
gen Conf_Adap=lnAdap*Conf_UCDP

reghdfe SinhGAP_FIRSTEdgar Conf_Adap lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents lnenv_expend   [pw=eb_WUCDP] if year  > 2014 & Income==0 , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MAtPAFCFAdap 


esttab MAtPAFCFAdap using "$FIN\Table\MAtPAFCFAdap.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(Conf_Adap) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes 
	
	
	
	
	
	
**** Grant Climate finance*****


gen lnGrant= log(Climate_grant) 
gen Conf_Grant=lnGrant*Conf_UCDP

reghdfe SinhGAP_FIRSTEdgar Conf_Grant lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents lnenv_expend   [pw=eb_WUCDP] if year  > 2014 & Income==0 , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MAtPAFCFAGrant 


esttab MAtPAFCFAGrant using "$FIN\Table\MAtPAFCFAGrant.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(Conf_Grant) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes 


	
	
**** 	Debt Climate finance*****


gen lnDebt= log(Climate_debt_instrument) 
gen Conf_debt=lnDebt*Conf_UCDP

reghdfe SinhGAP_FIRSTEdgar Conf_debt lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents lnenv_expend   [pw=eb_WUCDP] if year  > 2014 & Income==0 , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MAtPAFCFADebt 


esttab MAtPAFCFADebt using "$FIN\Table\MAtPAFCFADebt.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(Conf_debt) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes 


	
	
	
	drop _merge
***** Global contrefactual analysis ******
* Merge propre (éviter m:m si possible : idéalement 1:1)
merge m:m iso3 year using "$FIN\Edgar2025.dta"
drop if _merge == 2    // on garde seulement les observations présentes dans ta base principale
drop _merge

* Régression principale
reghdfe SinhGAP_FIRSTEdgar ///
    Conf_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP ///
    wdi_urban_pop ln_pop_density WDI_pop_growth WDI_gini ///
    corr_embezz_exec WDI_forest_land ln_nat_res_rents ///
    [pw = eb_WUCDP] if year > 2014, absorb(isocode year) vce(robust)

* Coefficient de conflit
scalar beta = _b[Conf_UCDP]
display "Effet marginal d'un conflit sur le gap : " beta

preserve
    * On travaille uniquement sur l'échantillon effectivement utilisé dans la régression
    keep if e(sample)

    * Vérifie bien que le nom est celui-ci (sinon adapte) :
    * Global_Emissions Share_Global Share_Global_pct

    * Gain sur le gap (en unité du gap) pour chaque pays-année si absence de conflits
    gen double dGap_it =  beta * Conf_UCDP

    * Contribution pondérée par la part dans les émissions mondiales
    gen double dGap_weighted_it = dGap_it * Share_Global

    * Indicateur pays-année avec au moins un conflit
    gen byte conflict = Conf_UCDP > 0

    * Agrégation par année : décomposition conflit / non-conflit
    collapse ///
        (sum) dGap_world     = dGap_weighted_it ///
        (sum) dGap_conflict  = dGap_weighted_it if conflict == 1, ///
        by(year)

    * Si certaines années n'ont pas de conflits, dGap_conflict sera manquant -> on met 0
    replace dGap_conflict = 0 if missing(dGap_conflict)

    * Contribution des pays sans conflit (par construction, souvent ≈ 0)
    gen double dGap_noconflict = dGap_world - dGap_conflict

    * ----------------------------
    * 1) GRAPHIQUE annuel
    * ----------------------------
    twoway ///
        (line dGap_conflict   year, lpattern(solid) lwidth(medthick)) ///
        (line dGap_noconflict year, lpattern(dash)  lwidth(medthick)) ///
        (line dGap_world      year, lpattern(shortdash_dot) lwidth(medthin)), ///
        yline(0, lpattern(dotted)) ///
        legend(order(1 "Conflict-affected countries" ///
                     2 "Non-conflict countries" ///
                     3 "Global total") ///
               pos(1.5) ring(0) col(1)) ///
        xtitle("Year") ///
        ytitle("Annual loss in climate performance (KtCO2eq)") ///
        title("")

    * Si tu veux sauvegarder le graphique :
    * graph export "Global_loss_conflict_vs_noconflict.png", replace

    * ----------------------------
    * 2) TABLEAU annuel
    * ----------------------------
    list year dGap_conflict dGap_noconflict dGap_world, sepby(year) noobs

    * Si tu veux une version .tex :
    * estpost tabstat dGap_conflict dGap_noconflict dGap_world, ///
    *     by(year) stats(mean sum)
    * esttab using "Table_Global_Loss_byYear.tex", replace

    * ----------------------------
    * 3) Perte globale cumulée sur toute la période
    * ----------------------------
    quietly summarize dGap_world
    scalar global_loss_world = r(sum)

    quietly summarize dGap_conflict
    scalar global_loss_conflict = r(sum)

    quietly summarize dGap_noconflict
    scalar global_loss_noconflict = r(sum)

    display "Perte globale cumulée (monde, toutes années) : " global_loss_world
    display "Perte cumulée imputable aux pays en conflit   : " global_loss_conflict
    display "Perte cumulée imputable aux pays sans conflit : " global_loss_noconflict

restore


	
	
	
	
	
	
	
	
	
	
	
	
	

	
****************************
* Second Generation of NDC
***************************

use "$FIN\BestdataSecond1per.dta", clear 


xtset isocode year

ebalance Attack ///
    lnGDPpc ln_pop_density  WDI_pop_growth ///
    ln_nat_res_rents WDI_forest_land WDI_gini WDI_armed_share_lf ///
    corr_publicsector dem_liberal protests, generate(eb_WUCDPAtt) tolerance(1e-5) 
	
	

* === Define global for variable labels (short & English) ===
global varlabels ///
    SinhGap_To_targetKyotoEdgar  "Emission gap (sinh)" ///
    Conf_UCDP                    "Conflict (UCDP)" ///
    lnGDPpc                      "GDP per capita (log)" ///
    lnGDPpc2                     "(GDP per capita)^2 (log)" ///
    lnTrade                      "Trade openness (log)" ///
    ln_FDI                       "FDI inflows (log)" ///
    IndMVAcosGDP                 "Industry VA (\% GDP)" ///
    wdi_urban_pop                "Urban pop. (\%)" ///
    ln_pop_density               "Pop. density (log)" ///
    WDI_pop_growth               "Pop. growth (\%)" ///
    WDI_gini                     "Gini index" ///
    corr_embezz_exec             "Exec. corruption" ///
    WDI_forest_land              "Forest area (\%)" ///
    ln_nat_res_rents             "Nat. res. rents (log)"




****************
* Table 2 Column 3
****************
reghdfe SinhGAP_SecondEdgar Conf_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents   [pw=eb_WUCDP] if year > 2014   , absorb(isocode year)
estadd local Controls "Yes" 
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MPPAS 
esttab MPPAS using "$FIN\Table\MPPAS.tex", replace se label star(* 0.10 ** 0.05 *** 0.01) b(%9.3f) se(%9.3f) booktabs varlabels($varlabels) ///
    stats(N  r2_a  CountryFE YearFE, ///
          labels("Observations"  "Adj.R^2" "Country FE" "Year FE"))

	
	
	
	

* GMM 	  
xtabond2 SinhGAP_SecondEdgar L.SinhGAP_SecondEdgar ///
    Conf_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP ///
    wdi_urban_pop ln_pop_density WDI_pop_growth WDI_gini ///
    D.corr_embezz_exec D.WDI_forest_land ln_nat_res_rents i.year ///
    if year > 2014 , ///
    gmm(L1.SinhGAP_SecondEdgar Conf_UCDP  ln_pop_density wdi_urban_pop ln_nat_res_rents WDI_forest_land, collapse lag(2 1)) ///
    ivstyle( ED  lnGDPpc lnGDPpc2 lnTrade  ln_FDI IndMVAcosGDP ///
               WDI_pop_growth WDI_gini ///
            corr_embezz_exec   i.year, equation(level)) twostep  
	  
		  
estadd local Controls "Yes"
eststo GMMPAS	  
esttab  GMMPAS using "$FIN\Table\GMMPAS.tex", replace se b(3) se(3) ///
keep(L.SinhGAP_SecondEdgar Conf_UCDP) ///
stats(N  N_g k_inst ar1p ar2p hansenp Controls, ///
labels("Observations"  "Number of groups" "Nb. Instruments" "AR(1) p-val" "AR(2) p-val" "Hansen p-val" "Controls")) ///
title("System GMM results: Key coefficients") ///
mtitle("") label nogaps compress
		  
		  
***************************************************************************************	 
********Dynamic treatment effect: de Chaisemartin and D'Haultfoeuille (2024a)**********
***************************************************************************************

did_multiplegt_dyn	SinhGAP_SecondEdgar isocode year Conf_UCDP if year > 2014, placebo(3)   cluster(isocode) 









  
		  
		  
****************
* Table 2 Column 3
****************
reghdfe GAP_SecondEdgarPERCENT Conf_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents   [pw=eb_WUCDP] if year > 2014   , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MR1PAS 


esttab MR1PAS using "$FIN\Table\MR1PAS.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(Conf_UCDP) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes










**************
* Placebo test 
**************


		





* Fake Teatement 

preserve
keep if year > 2014

* Pays jamais traités
by isocode: egen ever_treat = max(Conf_UCDP)
gen Conf_fake = 0
replace Conf_fake = (runiform()<0.10) if ever_treat==0  // 10% de faux traités

* Poids EB pour ce faux traitement
ebalance Conf_fake lnGDPpc ln_pop_density WDI_pop_growth ln_nat_res_rents WDI_forest_land WDI_gini corr_embezz_exec wdi_urban_pop lnTrade ln_FDI IndMVAcosGDP lnGDPpc lnGDPpc2, generate(w_eb_fake) tolerance(1e-8)

* Régression placebo
reghdfe SinhGAP_SecondEdgar ///
        Conf_fake lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP ///
        wdi_urban_pop ln_pop_density WDI_pop_growth WDI_gini ///
        corr_embezz_exec WDI_forest_land ln_nat_res_rents ///
        [pw=w_eb_fake], absorb(isocode year) vce(cluster isocode)
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"

eststo placebo_fake


esttab placebo_fake using "$FIN\Table\MR2PAS.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(Conf_fake) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes




restore


*** Dynamic treatment : 




















replace Target_type_Second_NDC = subinstr(Target_type_Second_NDC, "�", "", .)



*** Exclusion of Countries declaring carbon intensity target 

reghdfe SinhGAP_SecondEdgar Conf_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents   [pw=eb_WUCDP] if year > 2014 &  Target_type_Second_NDC =="GHGtarget" & iso3!="USA", absorb(isocode year)
estadd local Controls "Yes" 
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MR3PAS 

esttab MR3PAS using "$FIN\Table\MR3PAS.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(Conf_UCDP) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes




******************
* Table 4 Column 3
*******************
ivreg2 Gap_To_targetKyotoEdgarPercent (Conf_UCDP=    media_fragonline    ) lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_publicsector WDI_forest_land ln_nat_res_rents i.year i.isocode  [pw=eb_WUCDP] if year <2015  , robust 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MR3kyo 


gen deathPop = (deaths_total/PopulationUN)*100
gen lnNBConf =log(NBConf + 1)
	
ebct  lnGDPpc ln_pop_density WDI_pop_growth ln_nat_res_rents WDI_forest_land WDI_gini WDI_armed_share_lf corr_publicsector dem_liberal protests, treatvar(deathPop) 
rename _weight weight_deaths
*NB deaths 
reghdfe SinhGAP_SecondEdgar deathPop lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land    [pw=weight_deaths] if year > 2014 , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MH1PAS  

esttab MH1PAS using "$FIN\Table\MH1PAS.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(deathPop) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes


* NB Conf 

ebct  lnGDPpc ln_pop_density WDI_pop_growth ln_nat_res_rents WDI_forest_land WDI_gini WDI_armed_share_lf corr_publicsector dem_liberal protests, treatvar(NBConf) 
rename _weight weight_NBconf

reghdfe SinhGAP_SecondEdgar NBConf lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land    [pw=weight_NBconf] if year > 2014 , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MH1PASNB 

esttab MH1PASNB using "$FIN\Table\MH1PASNB.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(NBConf) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes




******************
* Type of Conflict
******************

* Intra Conflict 
reghdfe SinhGAP_SecondEdgar conf_intra_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land    [pw=eb_WUCDP_Intra] if year > 2014   , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MH2PASint 


esttab MH2PASint using "$FIN\Table\MH2PASint.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(conf_intra_UCDP) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes




* Inter Conflict

reghdfe SinhGAP_SecondEdgar conf_inter_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land    [pw=eb_WUCDP_inter] if year > 2014   , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MH2PASinter 


esttab MH2PASinter using "$FIN\Table\MH2PASinter.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(conf_inter_UCDP) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes


* Non state conflict 


reghdfe SinhGAP_SecondEdgar conf_nonstate_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land    [pw=eb_WUCDP_NS] if year > 2014   , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MH2PASNS 

esttab MH2PASNS using "$FIN\Table\MH2PASNS.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(conf_nonstate_UCDP) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes

	
	
	
	
	
	
	

* Development Level 


*****************
* Conditionality
*****************


*Unconditional Target 
 
reghdfe SinhGAP_EdgarSecUncond Conf_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land     [pw=eb_WUCDP] if year > 2014   , absorb(isocode year) vce(cluster  year)
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MH3PASuncond 

esttab MH3PASuncond using "$FIN\Table\MH3PASuncond.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(Conf_UCDP) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes

*Conditional Target 

reghdfe SinhGAP_EdgarSecCond Conf_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land     [pw=eb_WUCDP] if year > 2014   , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MH3PAScond 


esttab MH3PAScond using "$FIN\Table\MH3PAScond.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(Conf_UCDP) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes




***********************
* Level of development 
***********************

* Developed Countries 

reghdfe SinhGAP_SecondEdgar Conf_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land     [pw=eb_WUCDP] if Income==1 & year > 2014   , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MH4PAShigh 

esttab MH4PAShigh using "$FIN\Table\MH4PAShigh.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(Conf_UCDP) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes


* Developing Countries 

reghdfe SinhGAP_SecondEdgar Conf_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land     [pw=eb_WUCDP] if Income==0 & year > 2014   , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MH4PASlow 


esttab MH4PASlow using "$FIN\Table\MH4PASlow.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(Conf_UCDP) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes
















******************
 ******Chanels ****
 ******************
 
 
 
 
ttest env_expend if year > 2014 , by(Conf_UCDP)
bysort isocode: egen ever_conflict = max(Conf_UCDP)
summarize env_expend if year > 2014 & ever_conflict == 0


ttest MilSpend_govspendshare if year > 2014 , by(Conf_UCDP)
summarize MilSpend_govspendshare if year > 2014 & ever_conflict == 0
 
 foreach v in wdi_fossil_energy IRENA_REGEN  wdi_renew_energy env_expend MilSpend_gdpshare {
 	egen mean_`v'=mean(`v')
	replace `v'=mean_`v' if missing(`v')
	gen ln`v'=log(`v'+1)
	drop mean_`v'
 }


 ***Energy transition*  
 
ebct  lnGDPpc ln_pop_density WDI_pop_growth ln_nat_res_rents WDI_forest_land WDI_gini WDI_armed_share_lf corr_publicsector dem_liberal protests IRENA_REGEN, treatvar(conf_intra_UCDP)
rename _weight weightConfRE
ebct  lnGDPpc ln_pop_density WDI_pop_growth ln_nat_res_rents WDI_forest_land WDI_gini WDI_armed_share_lf corr_publicsector dem_liberal protests NBConf  , treatvar(lnwdi_renew_energy)
rename _weight weightRE

 
 *** Effect of conflict on RE consumption
reghdfe lnwdi_renew_energy Conf_UCDP  lnGDPpc lnGDPpc2 lnTrade ln_FDI  IndMVAcosGDP wdi_urban_pop ln_pop_density  WDI_gini corr_embezz_exec WDI_forest_land  [pw=weightConfRE]    if year > 2014   , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MCPASRE1

 esttab MCPASRE1 using "$FIN\Table\MCPASRE1.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(Conf_UCDP) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes
 


 *** Effect of RE consumption on second NDCS Gap
reghdfe SinhGAP_SecondEdgar lnwdi_renew_energy lnGDPpc lnGDPpc2 lnTrade ln_FDI  IndMVAcosGDP wdi_urban_pop ln_pop_density  WDI_gini corr_embezz_exec WDI_forest_land    [pw=weightRE] if year > 2014   , absorb( isocode year)  vce(cluster isocode year ) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MCPASRE2
 
  esttab MCPASRE2 using "$FIN\Table\MCPASRE2.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(lnwdi_renew_energy) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes
 
 
 
 
 
 
 
 
 *********************************
 ***Environnemental expenditure 
 *******************************


reghdfe SinhGAP_SecondEdgar Conf_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents lnenv_expend   [pw=eb_WUCDP] if year > 2014  , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MCPASEnv 

esttab MCPASEnv using "$FIN\Table\MCPASEnv.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(Conf_UCDP) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes

 
 
 **********************
 * Attenuation factors 
 **********************
 egen meanWDI_tax_gdp=mean(WDI_tax_gdp) 
 replace WDI_tax_gdp= meanWDI_tax_gdp if missing(WDI_tax_gdp)
 gen lntax=log(WDI_tax_gdp)

 gen ConFisc = Conf_UCDP*lntax
 
 reghdfe SinhGAP_SecondEdgar ConFisc   lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents lnenv_expend   [pw=eb_WUCDP] if year > 2014  , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MAtPAS 

 
esttab MAtPAS using "$FIN\Table\MAtPAS.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(ConFisc) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes 
	
	

	
	
	
***** Innovation*****

br iso3 year WDI_patent_res
bysort iso3 : egen meanPatent=mean(WDI_patent_res)
replace WDI_patent_res = meanPatent if missing(WDI_patent_res)
gen lnPat=log(WDI_patent_res + 1)
gen Conf_Pat = Conf_UCDP*lnPat


reghdfe SinhGAP_SecondEdgar Conf_Pat  lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents    [pw=eb_WUCDP] if year > 2014   , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MAtPASPatent


esttab MAtPASPatent using "$FIN\Table\MAtPASPatent.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(Conf_Pat) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes 


*** Double attenuation factors****

gen conf_fisc_Pat= Conf_Pat*lntax


reghdfe SinhGAP_SecondEdgar conf_fisc_Pat  lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents    [pw=eb_WUCDP] if year > 2014  , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MAtPAS_FiscPatent

	
esttab MAtPAS_FiscPatent using "$FIN\Table\MAtPAS_FiscPatent.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(conf_fisc_Pat) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes 
	
 
 
 
 
* ODA developping countries 
	
gen lnODA=log(wdi_oda_gni)

gen ConfODA= Conf_UCDP*wdi_oda_gni
		
reghdfe SinhGAP_SecondEdgar ConfODA  lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents lnenv_expend   [pw=eb_WUCDP] if year  > 2014 & Income==0 , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MAtPASODA 
	
esttab MAtPASODA using "$FIN\Table\MAtPASODA.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(ConfODA) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes 
	
	
	
*****Climate Finance******
drop _merge 
merge m:m iso3 year using "$FIN\Climate_Finance (2).dta"
drop if _merge==2
gen lnCF=log(Climate)
gen ConfCF=Conf_UCDP*lnCF


reghdfe SinhGAP_SecondEdgar ConfCF lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents lnenv_expend   [pw=eb_WUCDP] if year  > 2014 & Income==0 , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MAtPASCF 


esttab MAtPASCF using "$FIN\Table\MAtPASCF.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(ConfCF) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes 
	
	

	
	
	
***** Mitigation finance***** 
 
gen lnMit= log(Mitigation) 
gen Conf_Mit=lnMit*Conf_UCDP

reghdfe SinhGAP_SecondEdgar Conf_Mit lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents lnenv_expend   [pw=eb_WUCDP] if year  > 2014 & Income==0 , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MAtPASCFMit 


esttab MAtPASCFMit using "$FIN\Table\MAtPASCFMit.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(Conf_Mit) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes 
	
	
	
	
***** Adaptation finance***** 
 
gen lnAdap= log(Adaptation) 
gen Conf_Adap=lnAdap*Conf_UCDP

reghdfe SinhGAP_SecondEdgar Conf_Adap lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents lnenv_expend   [pw=eb_WUCDP] if year  > 2014 & Income==0 , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MAtPASCFAdap 


esttab MAtPASCFAdap using "$FIN\Table\MAtPASCFAdap.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(Conf_Adap) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes 
	
	
	
**** Grant Climate finance*****


gen lnGrant= log(Climate_grant) 
gen Conf_Grant=lnGrant*Conf_UCDP

reghdfe SinhGAP_SecondEdgar Conf_Grant lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents lnenv_expend   [pw=eb_WUCDP] if year  > 2014 & Income==0 , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MAtPASCFAGrant 


esttab MAtPASCFAGrant using "$FIN\Table\MAtPASCFAGrant.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(Conf_Grant) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes 


	
	
**** 	Debt Climate finance*****


gen lnDebt= log(Climate_debt_instrument) 
gen Conf_debt=lnDebt*Conf_UCDP

reghdfe SinhGAP_SecondEdgar Conf_debt lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP wdi_urban_pop ln_pop_density WDI_pop_growth  WDI_gini corr_embezz_exec WDI_forest_land ln_nat_res_rents lnenv_expend   [pw=eb_WUCDP] if year  > 2014 & Income==0 , absorb(isocode year) 
estadd local Controls "Yes"
estadd local CountryFE "Yes"
estadd local YearFE "Yes"
eststo MAtPASCFADebt 


esttab MAtPASCFADebt using "$FIN\Table\MAtPASCFADebt.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    keep(Conf_debt) ///
    stats(N r2_a Controls CountryFE YearFE, ///
          labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
    addnotes("Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO$_2$ emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the hyperbolic sine transformation due to negative observations.") ///
    nomtitles nonotes 




	
******************************************
***** Global contrefactual analysis ******	
*******************************************
	
drop _merge

* Merge propre (éviter m:m si possible : idéalement 1:1)
merge m:m iso3 year using "$FIN\Edgar2025.dta"
drop if _merge == 2    // on garde seulement les observations présentes dans ta base principale
drop _merge

* Régression principale
reghdfe SinhGAP_SecondEdgar ///
    Conf_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP ///
    wdi_urban_pop ln_pop_density WDI_pop_growth WDI_gini ///
    corr_embezz_exec WDI_forest_land ln_nat_res_rents ///
    [pw = eb_WUCDP] if year > 2014, absorb(isocode year) vce(robust)

* Coefficient de conflit
scalar beta = _b[Conf_UCDP]
display "Effet marginal d'un conflit sur le gap : " beta

preserve
    * On travaille uniquement sur l'échantillon effectivement utilisé dans la régression
    keep if e(sample)

    * Vérifie bien que le nom est celui-ci (sinon adapte) :
    * Global_Emissions Share_Global Share_Global_pct

    * Gain sur le gap (en unité du gap) pour chaque pays-année si absence de conflits
    gen double dGap_it =  beta * Conf_UCDP

    * Contribution pondérée par la part dans les émissions mondiales
    gen double dGap_weighted_it = dGap_it * Share_Global

    * Indicateur pays-année avec au moins un conflit
    gen byte conflict = Conf_UCDP > 0

    * Agrégation par année : décomposition conflit / non-conflit
    collapse ///
        (sum) dGap_world     = dGap_weighted_it ///
        (sum) dGap_conflict  = dGap_weighted_it if conflict == 1, ///
        by(year)

    * Si certaines années n'ont pas de conflits, dGap_conflict sera manquant -> on met 0
    replace dGap_conflict = 0 if missing(dGap_conflict)

    * Contribution des pays sans conflit (par construction, souvent ≈ 0)
    gen double dGap_noconflict = dGap_world - dGap_conflict

    * ----------------------------
    * 1) GRAPHIQUE annuel
    * ----------------------------
    twoway ///
        (line dGap_conflict   year, lpattern(solid) lwidth(medthick)) ///
        (line dGap_noconflict year, lpattern(dash)  lwidth(medthick)) ///
        (line dGap_world      year, lpattern(shortdash_dot) lwidth(medthin)), ///
        yline(0, lpattern(dotted)) ///
        legend(order(1 "Conflict-affected countries" ///
                     2 "Non-conflict countries" ///
                     3 "Global total") ///
               pos(2.2) ring(0) col(1)) ///
        xtitle("Year") ///
        ytitle("Annual loss in climate performance (KtCO2eq)") ///
        title("")

    * Si tu veux sauvegarder le graphique :
    * graph export "Global_loss_conflict_vs_noconflict.png", replace

    * ----------------------------
    * 2) TABLEAU annuel
    * ----------------------------
    list year dGap_conflict dGap_noconflict dGap_world, sepby(year) noobs

    * Si tu veux une version .tex :
    * estpost tabstat dGap_conflict dGap_noconflict dGap_world, ///
    *     by(year) stats(mean sum)
    * esttab using "Table_Global_Loss_byYear.tex", replace

    * ----------------------------
    * 3) Perte globale cumulée sur toute la période
    * ----------------------------
    quietly summarize dGap_world
    scalar global_loss_world = r(sum)

    quietly summarize dGap_conflict
    scalar global_loss_conflict = r(sum)

    quietly summarize dGap_noconflict
    scalar global_loss_noconflict = r(sum)

    display "Perte globale cumulée (monde, toutes années) : " global_loss_world
    display "Perte cumulée imputable aux pays en conflit   : " global_loss_conflict
    display "Perte cumulée imputable aux pays sans conflit : " global_loss_noconflict

restore

	

	
