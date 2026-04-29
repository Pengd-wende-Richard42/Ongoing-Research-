/****************************************************************************************
 Project: Climate Action in a Geofragmented World
 File:    02_estimations_and_robustness.do
 Purpose: Estimate the main models, robustness checks, heterogeneity analyses, and
          counterfactual exercises for Kyoto, first NDC, and second NDC samples.
 Author:  Pengd-Wende Richard NIKIEMA
 Notes:
 - This script assumes that the cleaned analytical datasets have already been created.
 - Raw and confidential input data are not included in the public repository.
 - Update the project paths before running the script.
****************************************************************************************/


/*==============================================================================
  0. Setup
==============================================================================*/

clear all
set more off
version 17

global FIN_DIR   "C:\Users\richm\Desktop\Ongoing-Research-\"
global TABLE_DIR "$FIN_DIR/Table"

capture mkdir "$TABLE_DIR"


/*==============================================================================
  1. Packages used in the analysis
==============================================================================*/

local packages moremata ftools reghdfe ivreg2 ranktest boottest ivreghdfe ///
               did_multiplegt estout xtabond2

foreach pkg of local packages {
    capture which `pkg'
    if _rc {
        ssc install `pkg', replace
    }
}


/*==============================================================================
  2. Common labels and controls
==============================================================================*/

global varlabels ///
    SinhGap_To_targetKyotoEdgar  "Emission gap (sinh)" ///
    SinhGAP_FIRSTEdgar           "Emission gap, first NDC (sinh)" ///
    SinhGAP_SecondEdgar          "Emission gap, second NDC (sinh)" ///
    Gap_To_targetKyotoEdgarPercent "Emission gap, Kyoto (%)" ///
    GAP_FIRSTEdgarPERCENT        "Emission gap, first NDC (%)" ///
    GAP_SecondEdgarPERCENT       "Emission gap, second NDC (%)" ///
    Conf_UCDP                    "Conflict (UCDP)" ///
    conf_intra_UCDP              "Intrastate conflict" ///
    conf_inter_UCDP              "Interstate conflict" ///
    conf_nonstate_UCDP           "Non-state conflict" ///
    deathPop                     "Conflict deaths per capita" ///
    NBConf                       "Number of conflict types" ///
    lnGDPpc                      "GDP per capita (log)" ///
    lnGDPpc2                     "(GDP per capita)^2 (log)" ///
    lnTrade                      "Trade openness (log)" ///
    ln_FDI                       "FDI inflows (log)" ///
    IndMVAcosGDP                 "Manufacturing VA (% GDP)" ///
    wdi_urban_pop                "Urban population (%)" ///
    ln_pop_density               "Population density (log)" ///
    WDI_pop_growth               "Population growth (%)" ///
    WDI_gini                     "Gini index" ///
    corr_embezz_exec             "Executive corruption" ///
    corr_publicsector            "Public sector corruption" ///
    WDI_forest_land              "Forest area (%)" ///
    ln_nat_res_rents             "Natural resource rents (log)" ///
    ConFisc                      "Conflict x fiscal capacity" ///
    Conf_Pat                     "Conflict x innovation" ///
    conf_fisc_Pat                "Conflict x fiscal capacity x innovation" ///
    ConfODA                      "Conflict x ODA" ///
    ConfCF                       "Conflict x climate finance" ///
    Conf_Mit                     "Conflict x mitigation finance" ///
    Conf_Adap                    "Conflict x adaptation finance" ///
    Conf_Grant                   "Conflict x climate grants" ///
    Conf_debt                    "Conflict x climate debt"

global controls ///
    lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP ///
    wdi_urban_pop ln_pop_density WDI_pop_growth WDI_gini ///
    corr_embezz_exec WDI_forest_land ln_nat_res_rents

global eb_controls ///
    lnGDPpc ln_pop_density WDI_pop_growth ln_nat_res_rents ///
    WDI_forest_land WDI_gini WDI_armed_share_lf ///
    corr_publicsector dem_liberal protests

global tabnote ///
    "Standard errors in parentheses. GAPKyoto, GAPPAFirst, and GAPPASecond denote the gaps between actual CO2 emissions and the targets under the Kyoto Protocol, the first and second Paris Agreement NDCs, respectively. Gap variables were normalized using the inverse hyperbolic sine transformation due to negative observations."


/*==============================================================================
  3. Small utilities
==============================================================================*/

capture program drop export_main_table
program define export_main_table
    /*
      Export a stored model with a consistent table style.
    */
    syntax name(name=modelname), USING(string) [KEEP(string) TITLE(string)]

    if "`keep'" == "" {
        esttab `modelname' using "`using'", replace ///
            se label star(* 0.10 ** 0.05 *** 0.01) ///
            b(%9.3f) se(%9.3f) booktabs ///
            varlabels($varlabels) ///
            stats(N r2_a Controls CountryFE YearFE, ///
                labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
            addnotes("$tabnote") nomtitles nonotes
    }
    else {
        esttab `modelname' using "`using'", replace ///
            se label star(* 0.10 ** 0.05 *** 0.01) ///
            b(%9.3f) se(%9.3f) booktabs ///
            varlabels($varlabels) keep(`keep') ///
            stats(N r2_a Controls CountryFE YearFE, ///
                labels("Observations" "Adj. R$^{2}$" "Controls" "Country FE" "Year FE")) ///
            addnotes("$tabnote") nomtitles nonotes
    }
end


capture program drop add_standard_flags
program define add_standard_flags
    estadd local Controls  "Yes"
    estadd local CountryFE "Yes"
    estadd local YearFE    "Yes"
end


capture program drop make_fake_treatment
program define make_fake_treatment
    /*
      Create a placebo conflict treatment among never-treated units.
    */
    syntax , TREAT(varname) NEWVAR(name) PROB(real)

    by isocode: egen ever_treat = max(`treat')
    gen `newvar' = 0
    replace `newvar' = (runiform() < `prob') if ever_treat == 0
    drop ever_treat
end


/*==============================================================================
  4. Kyoto period analysis
==============================================================================*/

use "$FIN_DIR/Kyoto_data.dta", clear
xtset isocode year

gen lndeath = log(deaths_total + 1)
gen deathPop = (deaths_total / PopulationUN) * 10000

* Balancing weights for conflict intensity.
capture drop _weight
ebct $eb_controls, treatvar(deathPop)
rename _weight weight_deaths_kyo


/*------------------------------------------------------------------------------
  4.1 Main Kyoto specification
------------------------------------------------------------------------------*/

reghdfe SinhGap_To_targetKyotoEdgar ///
    Conf_UCDP $controls [pw = eb_WUCDP] if year < 2015, ///
    absorb(isocode year) vce(robust)

add_standard_flags
eststo MPkyo

esttab MPkyo using "$TABLE_DIR/MPkyo.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs ///
    varlabels($varlabels) ///
    stats(N r2_a CountryFE YearFE, ///
        labels("Observations" "Adj. R$^{2}$" "Country FE" "Year FE"))


/*------------------------------------------------------------------------------
  4.2 Relative climate performance
------------------------------------------------------------------------------*/

reghdfe Gap_To_targetKyotoEdgarPercent ///
    Conf_UCDP $controls [pw = eb_WUCDP] if year < 2015, ///
    absorb(isocode year)

add_standard_flags
eststo MR1kyo

export_main_table MR1kyo, using("$TABLE_DIR/MR1kyo.tex") keep(Conf_UCDP)


/*------------------------------------------------------------------------------
  4.3 Dynamic treatment effects
------------------------------------------------------------------------------*/

did_multiplegt_dyn SinhGap_To_targetKyotoEdgar isocode year Conf_UCDP ///
    if year < 2015, placebo(3) effects_equal("all") cluster(isocode)

did_multiplegt_dyn SinhGap_To_targetKyotoEdgar isocode year Conf_UCDP ///
    if year < 2015, placebo(3) effects(3) cluster(isocode)


/*------------------------------------------------------------------------------
  4.4 Dynamic panel specification
------------------------------------------------------------------------------*/

xtabond2 SinhGap_To_targetKyotoEdgar L.SinhGap_To_targetKyotoEdgar ///
    Conf_UCDP $controls i.year if year < 2015, ///
    gmm(L.SinhGap_To_targetKyotoEdgar Conf_UCDP ln_pop_density ///
        wdi_urban_pop ln_nat_res_rents WDI_forest_land, collapse lag(2 1)) ///
    ivstyle(ED lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP ///
        WDI_pop_growth WDI_gini corr_embezz_exec i.year, equation(level)) ///
    twostep

eststo GMMkyo
estadd local Controls "Yes"

esttab GMMkyo using "$TABLE_DIR/GMMkyo.tex", replace ///
    se b(3) se(3) keep(L.SinhGap_To_targetKyotoEdgar Conf_UCDP) ///
    stats(N N_g k_inst ar1p ar2p hansenp Controls, ///
        labels("Observations" "Number of groups" "Nb. Instruments" ///
               "AR(1) p-val" "AR(2) p-val" "Hansen p-val" "Controls")) ///
    title("System GMM results: Key coefficients") ///
    mtitle("") label nogaps compress


/*------------------------------------------------------------------------------
  4.5 Placebo test
------------------------------------------------------------------------------*/

preserve
    keep if year < 2015

    make_fake_treatment, treat(Conf_UCDP) newvar(Conf_fake) prob(0.10)

    ebalance Conf_fake ///
        lnGDPpc ln_pop_density WDI_pop_growth ln_nat_res_rents ///
        WDI_forest_land WDI_gini corr_embezz_exec wdi_urban_pop ///
        lnTrade ln_FDI IndMVAcosGDP lnGDPpc2, ///
        generate(w_eb_fake) tolerance(1e-8)

    reghdfe SinhGap_To_targetKyotoEdgar ///
        Conf_fake $controls [pw = w_eb_fake], ///
        absorb(isocode year) vce(cluster isocode)

    add_standard_flags
    eststo placebo_kyo

    export_main_table placebo_kyo, using("$TABLE_DIR/MR2kyo.tex") keep(Conf_fake)
restore


/*------------------------------------------------------------------------------
  4.6 Conflict intensity and conflict type
------------------------------------------------------------------------------*/

reghdfe SinhGap_To_targetKyotoEdgar ///
    deathPop $controls [pw = weight_deaths_kyo] if year < 2015, ///
    absorb(isocode year)

add_standard_flags
eststo MH1kyo

export_main_table MH1kyo, using("$TABLE_DIR/MH1kyo.tex") keep(deathPop)


capture drop weight_NBconf
ebct $eb_controls, treatvar(NBConf)
rename _weight weight_NBconf

reghdfe SinhGap_To_targetKyotoEdgar ///
    NBConf $controls [pw = weight_NBconf] if year < 2015, ///
    absorb(isocode year)

add_standard_flags
eststo MH1kyoNB

export_main_table MH1kyoNB, using("$TABLE_DIR/MH1kyoNB.tex") keep(NBConf)


reghdfe SinhGap_To_targetKyotoEdgar ///
    conf_intra_UCDP $controls [pw = eb_WUCDP_Intra] if year < 2015, ///
    absorb(isocode year)

add_standard_flags
eststo MH2kyoint

export_main_table MH2kyoint, using("$TABLE_DIR/MH2kyoint.tex") keep(conf_intra_UCDP)


reghdfe SinhGap_To_targetKyotoEdgar ///
    conf_inter_UCDP $controls [pw = eb_WUCDP_inter] if year < 2015, ///
    absorb(isocode year)

add_standard_flags
eststo MH2kyointer

export_main_table MH2kyointer, using("$TABLE_DIR/MH2kyointer.tex") keep(conf_inter_UCDP)


reghdfe SinhGap_To_targetKyotoEdgar ///
    conf_nonstate_UCDP $controls [pw = eb_WUCDP_NS] if year < 2015, ///
    absorb(isocode year)

add_standard_flags
eststo MH2kyoNS

export_main_table MH2kyoNS, using("$TABLE_DIR/MH2kyoNS.tex") keep(conf_nonstate_UCDP)


/*------------------------------------------------------------------------------
  4.7 Attenuation factors
------------------------------------------------------------------------------*/

capture drop meanWDI_tax_gdp lntax ConFisc
egen meanWDI_tax_gdp = mean(WDI_tax_gdp)
replace WDI_tax_gdp = meanWDI_tax_gdp if missing(WDI_tax_gdp)
gen lntax = log(WDI_tax_gdp + 1)
gen ConFisc = Conf_UCDP * lntax

reghdfe SinhGap_To_targetKyotoEdgar ///
    ConFisc $controls [pw = eb_WUCDP] if year < 2015, ///
    absorb(isocode year)

add_standard_flags
eststo MAtkyo

export_main_table MAtkyo, using("$TABLE_DIR/MAtkyo.tex") keep(ConFisc)


capture drop meanPatent lnPat Conf_Pat
bysort iso3: egen meanPatent = mean(WDI_patent_res)
replace WDI_patent_res = meanPatent if missing(WDI_patent_res)
gen lnPat = log(WDI_patent_res + 1)
gen Conf_Pat = Conf_UCDP * lnPat

reghdfe SinhGap_To_targetKyotoEdgar ///
    Conf_Pat $controls [pw = eb_WUCDP] if year < 2015, ///
    absorb(isocode year)

add_standard_flags
eststo MAtkyoPatent

export_main_table MAtkyoPatent, using("$TABLE_DIR/MAtkyoPatent.tex") keep(Conf_Pat)


capture drop conf_fisc_Pat
gen conf_fisc_Pat = Conf_Pat * lntax

reghdfe SinhGap_To_targetKyotoEdgar ///
    conf_fisc_Pat $controls [pw = eb_WUCDP] if year < 2015, ///
    absorb(isocode year)

add_standard_flags
eststo MAtkyo_FiscPatent

export_main_table MAtkyo_FiscPatent, ///
    using("$TABLE_DIR/MAtkyo_FiscPatent.tex") keep(conf_fisc_Pat)


/*==============================================================================
  5. First NDC analysis
==============================================================================*/

use "$FIN_DIR/First002.dta", clear
xtset isocode year

capture drop eb_WUCDPAt
ebalance Conf_UCDP $eb_controls, generate(eb_WUCDPAt) tolerance(1e-5)


/*------------------------------------------------------------------------------
  5.1 Main first-NDC results
------------------------------------------------------------------------------*/

reghdfe SinhGAP_FIRSTEdgar ///
    Conf_UCDP $controls [pw = eb_WUCDP] if year > 2014, ///
    absorb(isocode year)

add_standard_flags
eststo MPPAF

esttab MPPAF using "$TABLE_DIR/MPPAF.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs varlabels($varlabels) ///
    stats(N r2_a CountryFE YearFE, ///
        labels("Observations" "Adj. R$^{2}$" "Country FE" "Year FE"))


reghdfe GAP_FIRSTEdgarPERCENT ///
    Conf_UCDP $controls [pw = eb_WUCDP] if year > 2014, ///
    absorb(isocode year)

add_standard_flags
eststo MR1PAF

export_main_table MR1PAF, using("$TABLE_DIR/MR1PAF.tex") keep(Conf_UCDP)


/*------------------------------------------------------------------------------
  5.2 Dynamic treatment effects and dynamic panel
------------------------------------------------------------------------------*/

did_multiplegt_dyn SinhGAP_FIRSTEdgar isocode year Conf_UCDP ///
    if year > 2014, placebo(3) effects(3) cluster(isocode)


xtabond2 SinhGAP_FIRSTEdgar L.SinhGAP_FIRSTEdgar ///
    Conf_UCDP $controls i.year if year > 2014, ///
    gmm(L.SinhGAP_FIRSTEdgar Conf_UCDP ln_pop_density ///
        wdi_urban_pop ln_nat_res_rents WDI_forest_land, collapse lag(2 1)) ///
    ivstyle(ED lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP ///
        WDI_pop_growth WDI_gini corr_embezz_exec i.year, equation(level)) ///
    twostep

estadd local Controls "Yes"
eststo GMMPAF

esttab GMMPAF using "$TABLE_DIR/GMMPAF.tex", replace ///
    se b(3) se(3) keep(L.SinhGAP_FIRSTEdgar Conf_UCDP) ///
    stats(N N_g k_inst ar1p ar2p hansenp Controls, ///
        labels("Observations" "Number of groups" "Nb. Instruments" ///
               "AR(1) p-val" "AR(2) p-val" "Hansen p-val" "Controls")) ///
    title("System GMM results: Key coefficients") ///
    mtitle("") label nogaps compress


/*------------------------------------------------------------------------------
  5.3 Placebo and sample restriction
------------------------------------------------------------------------------*/

preserve
    keep if year > 2014

    make_fake_treatment, treat(Conf_UCDP) newvar(Conf_fake) prob(0.10)

    ebalance Conf_fake ///
        lnGDPpc ln_pop_density WDI_pop_growth ln_nat_res_rents ///
        WDI_forest_land WDI_gini corr_embezz_exec wdi_urban_pop ///
        lnTrade ln_FDI IndMVAcosGDP lnGDPpc2, ///
        generate(w_eb_fake) tolerance(1e-8)

    reghdfe SinhGAP_FIRSTEdgar ///
        Conf_fake $controls [pw = w_eb_fake], ///
        absorb(isocode year) vce(cluster isocode)

    add_standard_flags
    eststo placebo_PAF

    export_main_table placebo_PAF, using("$TABLE_DIR/MR2PAF.tex") keep(Conf_fake)
restore


replace Target_type_First_NDC = subinstr(Target_type_First_NDC, "�", "", .)

reghdfe SinhGAP_FIRSTEdgar ///
    Conf_UCDP $controls [pw = eb_WUCDP] ///
    if year > 2014 & Target_type_First_NDC == "GHGtarget" & iso3 != "USA", ///
    absorb(isocode year)

add_standard_flags
eststo MR3PAF

export_main_table MR3PAF, using("$TABLE_DIR/MR3PAF.tex") keep(Conf_UCDP)


/*------------------------------------------------------------------------------
  5.4 Intensity, conflict type, conditionality, and heterogeneity
------------------------------------------------------------------------------*/

capture drop deathPop lnNBConf weight_deaths weight_NBconf
gen deathPop = (deaths_total / PopulationUN) * 100
gen lnNBConf = log(NBConf + 1)

ebct $eb_controls, treatvar(deathPop)
rename _weight weight_deaths

reghdfe SinhGAP_FIRSTEdgar ///
    deathPop $controls [pw = weight_deaths] if year > 2014, ///
    absorb(isocode year)

add_standard_flags
eststo MH1PAF

export_main_table MH1PAF, using("$TABLE_DIR/MH1PAF.tex") keep(deathPop)


ebct $eb_controls, treatvar(NBConf)
rename _weight weight_NBconf

reghdfe SinhGAP_FIRSTEdgar ///
    NBConf $controls [pw = weight_NBconf] if year > 2014, ///
    absorb(isocode year)

add_standard_flags
eststo MH1PAFNB

export_main_table MH1PAFNB, using("$TABLE_DIR/MH1PAFNB.tex") keep(NBConf)


foreach t in intra inter nonstate {
    local treat conf_`t'_UCDP

    if "`t'" == "intra"    local weight eb_WUCDP_Intra
    if "`t'" == "inter"    local weight eb_WUCDP_inter
    if "`t'" == "nonstate" local weight eb_WUCDP_NS

    reghdfe SinhGAP_FIRSTEdgar ///
        `treat' $controls [pw = `weight'] if year > 2014, ///
        absorb(isocode year)

    add_standard_flags
    eststo MH2PAF_`t'

    export_main_table MH2PAF_`t', ///
        using("$TABLE_DIR/MH2PAF_`t'.tex") keep(`treat')
}


reghdfe SinhGAP_FIRSTEdgarUncond ///
    Conf_UCDP $controls [pw = eb_WUCDP] if year > 2014, ///
    absorb(isocode year)

add_standard_flags
eststo MH3PAFuncond

export_main_table MH3PAFuncond, using("$TABLE_DIR/MH3PAFuncond.tex") keep(Conf_UCDP)


reghdfe SinhGAP_FIRSTEdgarcond ///
    Conf_UCDP $controls [pw = eb_WUCDP] if year > 2014, ///
    absorb(isocode year)

add_standard_flags
eststo MH3PAFcond

export_main_table MH3PAFcond, using("$TABLE_DIR/MH3PAFcond.tex") keep(Conf_UCDP)


foreach group in high low {
    if "`group'" == "high" local condition Income == 1
    if "`group'" == "low"  local condition Income == 0

    reghdfe SinhGAP_FIRSTEdgar ///
        Conf_UCDP $controls [pw = eb_WUCDP] ///
        if `condition' & year > 2014, absorb(isocode year)

    add_standard_flags
    eststo MH4PAF_`group'

    export_main_table MH4PAF_`group', ///
        using("$TABLE_DIR/MH4PAF_`group'.tex") keep(Conf_UCDP)
}


/*------------------------------------------------------------------------------
  5.5 Channels and attenuation factors
------------------------------------------------------------------------------*/

foreach v in wdi_fossil_energy IRENA_REGEN wdi_renew_energy env_expend MilSpend_gdpshare {
    capture drop mean_`v' ln`v'
    egen mean_`v' = mean(`v')
    replace `v' = mean_`v' if missing(`v')
    gen ln`v' = log(`v' + 1)
    drop mean_`v'
}

capture drop weightConfRE weightRE
ebct $eb_controls IRENA_REGEN, treatvar(conf_intra_UCDP)
rename _weight weightConfRE

ebct $eb_controls NBConf, treatvar(lnwdi_renew_energy)
rename _weight weightRE

reghdfe lnwdi_renew_energy ///
    Conf_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP ///
    wdi_urban_pop ln_pop_density WDI_gini corr_embezz_exec ///
    WDI_forest_land [pw = weightConfRE] if year > 2014, ///
    absorb(isocode year)

add_standard_flags
eststo MCPAFRE1

export_main_table MCPAFRE1, using("$TABLE_DIR/MCPAFRE1.tex") keep(Conf_UCDP)


reghdfe SinhGAP_FIRSTEdgar ///
    lnwdi_renew_energy lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP ///
    wdi_urban_pop ln_pop_density WDI_gini corr_embezz_exec ///
    WDI_forest_land [pw = weightRE] if year > 2014, ///
    absorb(isocode year) vce(cluster isocode year)

add_standard_flags
eststo MCPAFRE2

export_main_table MCPAFRE2, ///
    using("$TABLE_DIR/MCPAFRE2.tex") keep(lnwdi_renew_energy)


reghdfe SinhGAP_FIRSTEdgar ///
    Conf_UCDP $controls lnenv_expend [pw = eb_WUCDP] if year > 2014, ///
    absorb(isocode year)

add_standard_flags
eststo MCPAFEnv

export_main_table MCPAFEnv, using("$TABLE_DIR/MCPAFEnv.tex") keep(Conf_UCDP)


capture drop lntax ConFisc
egen meanWDI_tax_gdp = mean(WDI_tax_gdp)
replace WDI_tax_gdp = meanWDI_tax_gdp if missing(WDI_tax_gdp)
gen lntax = log(WDI_tax_gdp + 1)
gen ConFisc = Conf_UCDP * lntax

reghdfe SinhGAP_FIRSTEdgar ///
    ConFisc $controls [pw = eb_WUCDP] if year > 2014, ///
    absorb(isocode year)

add_standard_flags
eststo MAtPAF

export_main_table MAtPAF, using("$TABLE_DIR/MAtPAF.tex") keep(ConFisc)


capture drop meanPatent lnPat Conf_Pat conf_fisc_Pat
bysort iso3: egen meanPatent = mean(WDI_patent_res)
replace WDI_patent_res = meanPatent if missing(WDI_patent_res)
gen lnPat = log(WDI_patent_res + 1)
gen Conf_Pat = Conf_UCDP * lnPat
gen conf_fisc_Pat = Conf_Pat * lntax

foreach m in Conf_Pat conf_fisc_Pat {
    reghdfe SinhGAP_FIRSTEdgar ///
        `m' $controls [pw = eb_WUCDP] if year > 2014, ///
        absorb(isocode year)

    add_standard_flags
    eststo MAtPAF_`m'

    export_main_table MAtPAF_`m', ///
        using("$TABLE_DIR/MAtPAF_`m'.tex") keep(`m')
}


/*------------------------------------------------------------------------------
  5.6 Climate finance interactions
------------------------------------------------------------------------------*/

capture drop lnODA ConfODA
gen lnODA = log(wdi_oda_gni + 1)
gen ConfODA = Conf_UCDP * wdi_oda_gni

reghdfe SinhGAP_FIRSTEdgar ///
    ConfODA $controls [pw = eb_WUCDP] if year > 2014 & Income == 0, ///
    absorb(isocode year)

add_standard_flags
eststo MAtPAFODA

export_main_table MAtPAFODA, using("$TABLE_DIR/MAtPAFODA.tex") keep(ConfODA)


capture drop _merge
merge m:m iso3 year using "$FIN_DIR/Climate_Finance (2).dta"
drop if _merge == 2
drop _merge

foreach v in Climate Mitigation Adaptation Climate_grant Climate_debt_instrument {
    replace `v' = 0 if missing(`v')
}

gen lnCF    = log(Climate + 1)
gen lnMit   = log(Mitigation + 1)
gen lnAdap  = log(Adaptation + 1)
gen lnGrant = log(Climate_grant + 1)
gen lnDebt  = log(Climate_debt_instrument + 1)

gen ConfCF    = Conf_UCDP * lnCF
gen Conf_Mit  = Conf_UCDP * lnMit
gen Conf_Adap = Conf_UCDP * lnAdap
gen Conf_Grant = Conf_UCDP * lnGrant
gen Conf_debt = Conf_UCDP * lnDebt

foreach m in ConfCF Conf_Mit Conf_Adap Conf_Grant Conf_debt {
    reghdfe SinhGAP_FIRSTEdgar ///
        `m' $controls lnenv_expend [pw = eb_WUCDP] ///
        if year > 2014 & Income == 0, absorb(isocode year)

    add_standard_flags
    eststo MAtPAF_`m'

    export_main_table MAtPAF_`m', ///
        using("$TABLE_DIR/MAtPAF_`m'.tex") keep(`m')
}


/*------------------------------------------------------------------------------
  5.7 Global counterfactual exercise
------------------------------------------------------------------------------*/

capture drop _merge
merge 1:1 iso3 year using "$FIN_DIR/Edgar2025.dta"
drop if _merge == 2
drop _merge

reghdfe SinhGAP_FIRSTEdgar ///
    Conf_UCDP $controls [pw = eb_WUCDP] if year > 2014, ///
    absorb(isocode year) vce(robust)

scalar beta = _b[Conf_UCDP]

preserve
    keep if e(sample)

    gen double dGap_it = beta * Conf_UCDP
    gen double dGap_weighted_it = dGap_it * Share_Global
    gen byte conflict = Conf_UCDP > 0

    collapse ///
        (sum) dGap_world = dGap_weighted_it ///
        (sum) dGap_conflict = dGap_weighted_it if conflict == 1, ///
        by(year)

    replace dGap_conflict = 0 if missing(dGap_conflict)
    gen double dGap_noconflict = dGap_world - dGap_conflict

    twoway ///
        (line dGap_conflict year, lpattern(solid) lwidth(medthick)) ///
        (line dGap_noconflict year, lpattern(dash) lwidth(medthick)) ///
        (line dGap_world year, lpattern(shortdash_dot) lwidth(medthin)), ///
        yline(0, lpattern(dotted)) ///
        legend(order(1 "Conflict-affected countries" ///
                     2 "Non-conflict countries" ///
                     3 "Global total") ///
               position(2) ring(0) col(1)) ///
        xtitle("Year") ///
        ytitle("Annual loss in climate performance (KtCO2eq)") ///
        title("")

    graph export "$TABLE_DIR/global_counterfactual_first_ndc.png", replace

    quietly summarize dGap_world
    scalar global_loss_world = r(sum)

    quietly summarize dGap_conflict
    scalar global_loss_conflict = r(sum)

    quietly summarize dGap_noconflict
    scalar global_loss_noconflict = r(sum)

    display "Global cumulative loss: " global_loss_world
    display "Cumulative loss in conflict-affected countries: " global_loss_conflict
    display "Cumulative loss in non-conflict countries: " global_loss_noconflict
restore


/*==============================================================================
  6. Second NDC analysis
==============================================================================*/

use "$FIN_DIR/BestdataSecond1per.dta", clear
xtset isocode year

capture drop eb_WUCDPAtt
ebalance Attack $eb_controls, generate(eb_WUCDPAtt) tolerance(1e-5)


/*------------------------------------------------------------------------------
  6.1 Main second-NDC results
------------------------------------------------------------------------------*/

reghdfe SinhGAP_SecondEdgar ///
    Conf_UCDP $controls [pw = eb_WUCDP] if year > 2014, ///
    absorb(isocode year)

add_standard_flags
eststo MPPAS

esttab MPPAS using "$TABLE_DIR/MPPAS.tex", replace ///
    se label star(* 0.10 ** 0.05 *** 0.01) ///
    b(%9.3f) se(%9.3f) booktabs varlabels($varlabels) ///
    stats(N r2_a CountryFE YearFE, ///
        labels("Observations" "Adj. R$^{2}$" "Country FE" "Year FE"))


reghdfe GAP_SecondEdgarPERCENT ///
    Conf_UCDP $controls [pw = eb_WUCDP] if year > 2014, ///
    absorb(isocode year)

add_standard_flags
eststo MR1PAS

export_main_table MR1PAS, using("$TABLE_DIR/MR1PAS.tex") keep(Conf_UCDP)


/*------------------------------------------------------------------------------
  6.2 Dynamic effects and dynamic panel
------------------------------------------------------------------------------*/

xtabond2 SinhGAP_SecondEdgar L.SinhGAP_SecondEdgar ///
    Conf_UCDP $controls i.year if year > 2014, ///
    gmm(L.SinhGAP_SecondEdgar Conf_UCDP ln_pop_density ///
        wdi_urban_pop ln_nat_res_rents WDI_forest_land, collapse lag(2 1)) ///
    ivstyle(ED lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP ///
        WDI_pop_growth WDI_gini corr_embezz_exec i.year, equation(level)) ///
    twostep

estadd local Controls "Yes"
eststo GMMPAS

esttab GMMPAS using "$TABLE_DIR/GMMPAS.tex", replace ///
    se b(3) se(3) keep(L.SinhGAP_SecondEdgar Conf_UCDP) ///
    stats(N N_g k_inst ar1p ar2p hansenp Controls, ///
        labels("Observations" "Number of groups" "Nb. Instruments" ///
               "AR(1) p-val" "AR(2) p-val" "Hansen p-val" "Controls")) ///
    title("System GMM results: Key coefficients") ///
    mtitle("") label nogaps compress


did_multiplegt_dyn SinhGAP_SecondEdgar isocode year Conf_UCDP ///
    if year > 2014, placebo(3) cluster(isocode)


/*------------------------------------------------------------------------------
  6.3 Placebo and sample restriction
------------------------------------------------------------------------------*/

preserve
    keep if year > 2014

    make_fake_treatment, treat(Conf_UCDP) newvar(Conf_fake) prob(0.10)

    ebalance Conf_fake ///
        lnGDPpc ln_pop_density WDI_pop_growth ln_nat_res_rents ///
        WDI_forest_land WDI_gini corr_embezz_exec wdi_urban_pop ///
        lnTrade ln_FDI IndMVAcosGDP lnGDPpc2, ///
        generate(w_eb_fake) tolerance(1e-8)

    reghdfe SinhGAP_SecondEdgar ///
        Conf_fake $controls [pw = w_eb_fake], ///
        absorb(isocode year) vce(cluster isocode)

    add_standard_flags
    eststo placebo_PAS

    export_main_table placebo_PAS, using("$TABLE_DIR/MR2PAS.tex") keep(Conf_fake)
restore


replace Target_type_Second_NDC = subinstr(Target_type_Second_NDC, "�", "", .)

reghdfe SinhGAP_SecondEdgar ///
    Conf_UCDP $controls [pw = eb_WUCDP] ///
    if year > 2014 & Target_type_Second_NDC == "GHGtarget" & iso3 != "USA", ///
    absorb(isocode year)

add_standard_flags
eststo MR3PAS

export_main_table MR3PAS, using("$TABLE_DIR/MR3PAS.tex") keep(Conf_UCDP)


/*------------------------------------------------------------------------------
  6.4 Intensity, conflict type, conditionality, and heterogeneity
------------------------------------------------------------------------------*/

capture drop deathPop lnNBConf weight_deaths weight_NBconf
gen deathPop = (deaths_total / PopulationUN) * 100
gen lnNBConf = log(NBConf + 1)

ebct $eb_controls, treatvar(deathPop)
rename _weight weight_deaths

reghdfe SinhGAP_SecondEdgar ///
    deathPop $controls [pw = weight_deaths] if year > 2014, ///
    absorb(isocode year)

add_standard_flags
eststo MH1PAS

export_main_table MH1PAS, using("$TABLE_DIR/MH1PAS.tex") keep(deathPop)


ebct $eb_controls, treatvar(NBConf)
rename _weight weight_NBconf

reghdfe SinhGAP_SecondEdgar ///
    NBConf $controls [pw = weight_NBconf] if year > 2014, ///
    absorb(isocode year)

add_standard_flags
eststo MH1PASNB

export_main_table MH1PASNB, using("$TABLE_DIR/MH1PASNB.tex") keep(NBConf)


foreach t in intra inter nonstate {
    local treat conf_`t'_UCDP

    if "`t'" == "intra"    local weight eb_WUCDP_Intra
    if "`t'" == "inter"    local weight eb_WUCDP_inter
    if "`t'" == "nonstate" local weight eb_WUCDP_NS

    reghdfe SinhGAP_SecondEdgar ///
        `treat' $controls [pw = `weight'] if year > 2014, ///
        absorb(isocode year)

    add_standard_flags
    eststo MH2PAS_`t'

    export_main_table MH2PAS_`t', ///
        using("$TABLE_DIR/MH2PAS_`t'.tex") keep(`treat')
}


reghdfe SinhGAP_EdgarSecUncond ///
    Conf_UCDP $controls [pw = eb_WUCDP] if year > 2014, ///
    absorb(isocode year) vce(cluster year)

add_standard_flags
eststo MH3PASuncond

export_main_table MH3PASuncond, using("$TABLE_DIR/MH3PASuncond.tex") keep(Conf_UCDP)


reghdfe SinhGAP_EdgarSecCond ///
    Conf_UCDP $controls [pw = eb_WUCDP] if year > 2014, ///
    absorb(isocode year)

add_standard_flags
eststo MH3PAScond

export_main_table MH3PAScond, using("$TABLE_DIR/MH3PAScond.tex") keep(Conf_UCDP)


foreach group in high low {
    if "`group'" == "high" local condition Income == 1
    if "`group'" == "low"  local condition Income == 0

    reghdfe SinhGAP_SecondEdgar ///
        Conf_UCDP $controls [pw = eb_WUCDP] ///
        if `condition' & year > 2014, absorb(isocode year)

    add_standard_flags
    eststo MH4PAS_`group'

    export_main_table MH4PAS_`group', ///
        using("$TABLE_DIR/MH4PAS_`group'.tex") keep(Conf_UCDP)
}


/*------------------------------------------------------------------------------
  6.5 Channels and attenuation factors
------------------------------------------------------------------------------*/

foreach v in wdi_fossil_energy IRENA_REGEN wdi_renew_energy env_expend MilSpend_gdpshare {
    capture drop mean_`v' ln`v'
    egen mean_`v' = mean(`v')
    replace `v' = mean_`v' if missing(`v')
    gen ln`v' = log(`v' + 1)
    drop mean_`v'
}

capture drop weightConfRE weightRE
ebct $eb_controls IRENA_REGEN, treatvar(conf_intra_UCDP)
rename _weight weightConfRE

ebct $eb_controls NBConf, treatvar(lnwdi_renew_energy)
rename _weight weightRE


reghdfe lnwdi_renew_energy ///
    Conf_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP ///
    wdi_urban_pop ln_pop_density WDI_gini corr_embezz_exec ///
    WDI_forest_land [pw = weightConfRE] if year > 2014, ///
    absorb(isocode year)

add_standard_flags
eststo MCPASRE1

export_main_table MCPASRE1, using("$TABLE_DIR/MCPASRE1.tex") keep(Conf_UCDP)


reghdfe SinhGAP_SecondEdgar ///
    lnwdi_renew_energy lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP ///
    wdi_urban_pop ln_pop_density WDI_gini corr_embezz_exec ///
    WDI_forest_land [pw = weightRE] if year > 2014, ///
    absorb(isocode year) vce(cluster isocode year)

add_standard_flags
eststo MCPASRE2

export_main_table MCPASRE2, ///
    using("$TABLE_DIR/MCPASRE2.tex") keep(lnwdi_renew_energy)


reghdfe SinhGAP_SecondEdgar ///
    Conf_UCDP $controls lnenv_expend [pw = eb_WUCDP] if year > 2014, ///
    absorb(isocode year)

add_standard_flags
eststo MCPASEnv

export_main_table MCPASEnv, using("$TABLE_DIR/MCPASEnv.tex") keep(Conf_UCDP)


capture drop meanWDI_tax_gdp lntax ConFisc
egen meanWDI_tax_gdp = mean(WDI_tax_gdp)
replace WDI_tax_gdp = meanWDI_tax_gdp if missing(WDI_tax_gdp)
gen lntax = log(WDI_tax_gdp + 1)
gen ConFisc = Conf_UCDP * lntax

reghdfe SinhGAP_SecondEdgar ///
    ConFisc $controls lnenv_expend [pw = eb_WUCDP] if year > 2014, ///
    absorb(isocode year)

add_standard_flags
eststo MAtPAS

export_main_table MAtPAS, using("$TABLE_DIR/MAtPAS.tex") keep(ConFisc)


capture drop meanPatent lnPat Conf_Pat conf_fisc_Pat
bysort iso3: egen meanPatent = mean(WDI_patent_res)
replace WDI_patent_res = meanPatent if missing(WDI_patent_res)
gen lnPat = log(WDI_patent_res + 1)
gen Conf_Pat = Conf_UCDP * lnPat
gen conf_fisc_Pat = Conf_Pat * lntax

foreach m in Conf_Pat conf_fisc_Pat {
    reghdfe SinhGAP_SecondEdgar ///
        `m' $controls [pw = eb_WUCDP] if year > 2014, ///
        absorb(isocode year)

    add_standard_flags
    eststo MAtPAS_`m'

    export_main_table MAtPAS_`m', ///
        using("$TABLE_DIR/MAtPAS_`m'.tex") keep(`m')
}


/*------------------------------------------------------------------------------
  6.6 Climate finance interactions
------------------------------------------------------------------------------*/

capture drop lnODA ConfODA
gen lnODA = log(wdi_oda_gni + 1)
gen ConfODA = Conf_UCDP * wdi_oda_gni

reghdfe SinhGAP_SecondEdgar ///
    ConfODA $controls lnenv_expend [pw = eb_WUCDP] ///
    if year > 2014 & Income == 0, absorb(isocode year)

add_standard_flags
eststo MAtPASODA

export_main_table MAtPASODA, using("$TABLE_DIR/MAtPASODA.tex") keep(ConfODA)


capture drop _merge
merge m:m iso3 year using "$FIN_DIR/Climate_Finance (2).dta"
drop if _merge == 2
drop _merge

foreach v in Climate Mitigation Adaptation Climate_grant Climate_debt_instrument {
    replace `v' = 0 if missing(`v')
}

gen lnCF     = log(Climate + 1)
gen lnMit    = log(Mitigation + 1)
gen lnAdap   = log(Adaptation + 1)
gen lnGrant  = log(Climate_grant + 1)
gen lnDebt   = log(Climate_debt_instrument + 1)

gen ConfCF    = Conf_UCDP * lnCF
gen Conf_Mit  = Conf_UCDP * lnMit
gen Conf_Adap = Conf_UCDP * lnAdap
gen Conf_Grant = Conf_UCDP * lnGrant
gen Conf_debt = Conf_UCDP * lnDebt

foreach m in ConfCF Conf_Mit Conf_Adap Conf_Grant Conf_debt {
    reghdfe SinhGAP_SecondEdgar ///
        `m' $controls lnenv_expend [pw = eb_WUCDP] ///
        if year > 2014 & Income == 0, absorb(isocode year)

    add_standard_flags
    eststo MAtPAS_`m'

    export_main_table MAtPAS_`m', ///
        using("$TABLE_DIR/MAtPAS_`m'.tex") keep(`m')
}


/*------------------------------------------------------------------------------
  6.7 Global counterfactual exercise
------------------------------------------------------------------------------*/

capture drop _merge
merge m:m iso3 year using "$FIN_DIR/Edgar2025.dta"
drop if _merge == 2
drop _merge

reghdfe SinhGAP_SecondEdgar ///
    Conf_UCDP $controls [pw = eb_WUCDP] if year > 2014, ///
    absorb(isocode year) vce(robust)

scalar beta = _b[Conf_UCDP]

preserve
    keep if e(sample)

    gen double dGap_it = beta * Conf_UCDP
    gen double dGap_weighted_it = dGap_it * Share_Global
    gen byte conflict = Conf_UCDP > 0

    collapse ///
        (sum) dGap_world = dGap_weighted_it ///
        (sum) dGap_conflict = dGap_weighted_it if conflict == 1, ///
        by(year)

    replace dGap_conflict = 0 if missing(dGap_conflict)
    gen double dGap_noconflict = dGap_world - dGap_conflict

    twoway ///
        (line dGap_conflict year, lpattern(solid) lwidth(medthick)) ///
        (line dGap_noconflict year, lpattern(dash) lwidth(medthick)) ///
        (line dGap_world year, lpattern(shortdash_dot) lwidth(medthin)), ///
        yline(0, lpattern(dotted)) ///
        legend(order(1 "Conflict-affected countries" ///
                     2 "Non-conflict countries" ///
                     3 "Global total") ///
               position(2) ring(0) col(1)) ///
        xtitle("Year") ///
        ytitle("Annual loss in climate performance (KtCO2eq)") ///
        title("")

    graph export "$TABLE_DIR/global_counterfactual_second_ndc.png", replace

    quietly summarize dGap_world
    scalar global_loss_world = r(sum)

    quietly summarize dGap_conflict
    scalar global_loss_conflict = r(sum)

    quietly summarize dGap_noconflict
    scalar global_loss_noconflict = r(sum)

    display "Global cumulative loss: " global_loss_world
    display "Cumulative loss in conflict-affected countries: " global_loss_conflict
    display "Cumulative loss in non-conflict countries: " global_loss_noconflict
restore


display "Estimation and robustness script completed successfully."
