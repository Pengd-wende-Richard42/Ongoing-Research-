/****************************************************************************************
 Project: Climate Action in a Geofragmented World
 Purpose: Build the analytical panel, construct gap-to-target indicators, and estimate
          the relationship between armed conflict and climate performance.
 Author: Pengd-Wende Richard NIKIEMA
 Last updated: 2026

 Notes:
 - This script prepares country-year data used in the empirical analysis.
 - Raw files are not included in the public repository.
 - Before running the script, update the project paths below.
****************************************************************************************/


/*==============================================================================
  0. Project paths
==============================================================================*/

clear all
set more off
version 17

global PROJECT_DIR "C:\Users\richm\Desktop\Ongoing-Research-"
global DATA_DIR    "$PROJECT_DIR/data"
global OUT_DIR     "$PROJECT_DIR/output"
global FIN_DIR     "$PROJECT_DIR/Findata"


/*==============================================================================
  1. Helper program: nearest-neighbor imputation within country panels
==============================================================================*/

capture program drop fill_nearest_panel
program define fill_nearest_panel
    /*
      Fill missing numeric values using the closest available value in time,
      within each country panel.

      Required:
      - Panel must contain a country identifier and a year variable.
      - The data should already be sorted or xtset before use.
    */

    syntax , ID(varname) TIME(varname)

    ds, has(type numeric)
    local numvars `r(varlist)'
    local numvars : list numvars - `time'

    foreach v of local numvars {

        tempvar prev next yrprev yrnext dprev dnext

        bysort `id' (`time'): gen double `prev' = `v'
        by `id' (`time'): replace `prev' = `prev'[_n-1] if missing(`prev')

        bysort `id' (`time'): gen double `yrprev' = .
        by `id' (`time'): replace `yrprev' = `time' if !missing(`v')
        by `id' (`time'): replace `yrprev' = `yrprev'[_n-1] if missing(`yrprev')

        gsort `id' -`time'
        by `id': gen double `next' = `v'
        by `id': replace `next' = `next'[_n-1] if missing(`next')

        by `id': gen double `yrnext' = .
        by `id': replace `yrnext' = `time' if !missing(`v')
        by `id': replace `yrnext' = `yrnext'[_n-1] if missing(`yrnext')

        gsort `id' `time'

        gen double `dprev' = `time' - `yrprev'
        gen double `dnext' = `yrnext' - `time'

        replace `v' = `prev' if missing(`v') & ///
            ((`dprev' <= `dnext') | missing(`dnext'))

        replace `v' = `next' if missing(`v') & ///
            ((`dnext' < `dprev') | missing(`dprev'))
    }
end


/*==============================================================================
  2. Foreign Direct Investment data
==============================================================================*/

import delimited "$DATA_DIR/FDI.csv", clear

drop countryname timecode
rename time year
rename countrycode iso3
rename foreigndirectinvestmentnetinflow FDI

destring FDI, replace force

label variable iso3 "ISO3 country code"
label variable year "Calendar year"
label variable FDI  "Foreign direct investment, net inflows"

save "$DATA_DIR/FDI.dta", replace


/*==============================================================================
  3. V-Dem political and institutional variables
==============================================================================*/

use "$DATA_DIR/V-Dem-CY-Full+Others-v15.dta", clear

keep country_name country_text_id COWcode year ///
    v2x_polyarchy v2x_libdem ///
    v2xme_altinf v2x_freexp_altinf v2mecenefm v2meharjrn v2mebias ///
    v2meslfcen v2mecrit v2merange v2mecorrpt ///
    v2exbribe v2exembez v2excrptps ///
    v2pscohesv v2x_divparctrl v2xps_party ///
    v2smmefra v2smpolsoc v2cacamps

rename country_name      country
rename country_text_id   iso3
rename v2x_polyarchy     dem_electoral
rename v2x_libdem        dem_liberal
rename v2xme_altinf      press_altinfo
rename v2x_freexp_altinf press_freexp_altinfo
rename v2mecenefm        media_censor
rename v2meharjrn        media_harass
rename v2mebias          media_bias
rename v2meslfcen        media_selfcensor
rename v2mecrit          media_critical
rename v2merange         media_pluralism
rename v2mecorrpt        media_corruption
rename v2exbribe         corr_bribes_exec
rename v2exembez         corr_embezz_exec
rename v2excrptps        corr_publicsector
rename v2smmefra         media_fragonline
rename v2smpolsoc        Soc_polonline
rename v2cacamps         Politic_CamPol
rename v2pscohesv        partyCohesionLeg
rename v2x_divparctrl    Party_Control
rename v2xps_party       partyInstitutio

label variable country              "Country name"
label variable iso3                 "ISO3 country code"
label variable year                 "Calendar year"
label variable dem_electoral        "Electoral Democracy Index"
label variable dem_liberal          "Liberal Democracy Index"
label variable press_altinfo        "Alternative sources of information index"
label variable press_freexp_altinfo "Freedom of expression and alternative information"
label variable media_censor         "Government censorship effort - media"
label variable media_harass         "Harassment of journalists"
label variable media_bias           "Media bias"
label variable media_selfcensor     "Media self-censorship"
label variable media_critical       "Print and broadcast media critical"
label variable media_pluralism      "Media perspectives and pluralism"
label variable media_corruption     "Media corruption"
label variable corr_bribes_exec     "Executive bribery"
label variable corr_embezz_exec     "Executive embezzlement"
label variable corr_publicsector    "Public sector corruption"
label variable media_fragonline     "Online media fractionalization"
label variable Soc_polonline        "Online social polarization"
label variable Politic_CamPol       "Political camps polarization"
label variable partyCohesionLeg     "Legislative party cohesion"
label variable Party_Control        "Divided party control"
label variable partyInstitutio      "Party institutionalization"

gen gov_frag   = Party_Control
gen media_frag = media_fragonline
gen party_frag = 1 - partyCohesionLeg if !missing(partyCohesionLeg)

label variable gov_frag   "Government fragmentation proxy"
label variable media_frag "Online media fragmentation"
label variable party_frag "Party fragmentation: 1 - legislative party cohesion"

encode iso3, gen(isocode)
duplicates drop isocode year, force

xtset isocode year
tsfill, full
fill_nearest_panel, id(isocode) time(year)

drop if year < 1990
drop _* country COWcode isocode

save "$DATA_DIR/V_DEM_ready.dta", replace


/*==============================================================================
  4. UCDP conflict data
==============================================================================*/

use "$DATA_DIR/UCDP_clean_conflict_data.dta", clear

drop country_id country

rename sb_intrastate_exist          conf_intra_UCDP
rename sb_interstate_exist          conf_inter_UCDP
rename ns_exist                     conf_nonstate_UCDP
rename os_exist                     conf_one_sided_UCDP
rename sb_intrastate_deaths_best    deaths_intra
rename sb_interstate_deaths_best    deaths_inter
rename ns_total_deaths_best         deaths_nonstate
rename os_total_deaths_best         deaths_one_sided
rename cumulative_total_deaths_best deaths_cumul
rename total_deaths_best            deaths_total

label variable conf_intra_UCDP      "Intrastate conflict dummy, UCDP"
label variable conf_inter_UCDP      "Interstate conflict dummy, UCDP"
label variable conf_nonstate_UCDP   "Non-state conflict dummy, UCDP"
label variable conf_one_sided_UCDP  "One-sided violence dummy, UCDP"
label variable deaths_total         "Total conflict deaths, best estimate, UCDP"

encode iso3, gen(isocode)
drop if missing(year) | year <= 0
bysort isocode year: keep if _n == 1

xtset isocode year, yearly
tsfill, full
fill_nearest_panel, id(isocode) time(year)

drop if year < 1990
drop isocode

save "$DATA_DIR/UCDP_ready.dta", replace


/*==============================================================================
  5. UNIDO industrialization data
==============================================================================*/

use "$DATA_DIR/UNIDOdata.dta", clear

capture drop index

label variable UNGDPcos       "GDP at constant prices, UNIDO"
label variable UNGDPcur       "GDP at current prices, UNIDO"
label variable UNIndVAcos     "Industrial value added at constant prices, UNIDO"
label variable UNIndVAcur     "Industrial value added at current prices, UNIDO"
label variable UNIndMVAcos    "Manufacturing value added at constant prices, UNIDO"
label variable UNIndMVAcur    "Manufacturing value added at current prices, UNIDO"
label variable PopulationUN   "Population, UNIDO"
label variable IndVAcosGDP    "Industry VA as share of GDP, constant prices"
label variable IndVAcurGDP    "Industry VA as share of GDP, current prices"
label variable IndMVAcosGDP   "Manufacturing VA as share of GDP, constant prices"
label variable IndMVAcurGDP   "Manufacturing VA as share of GDP, current prices"

encode iso3, gen(isocode)
xtset isocode year, yearly

local unvars UNGDPcos UNGDPcur UNIndVAcos UNIndVAcur UNIndMVAcos UNIndMVAcur ///
             PopulationUN IndVAcosGDP IndVAcurGDP IndMVAcosGDP IndMVAcurGDP

foreach v of local unvars {
    bysort isocode (year): gen double ff_`v' = `v'
    by isocode (year): replace ff_`v' = ff_`v'[_n-1] if missing(ff_`v')
    replace `v' = ff_`v' if year == 2024 & missing(`v')
    drop ff_`v'
}

drop if year < 1990
drop isocode

save "$DATA_DIR/UNIDO_ready.dta", replace


/*==============================================================================
  6. World Development Indicators
==============================================================================*/

import delimited "$DATA_DIR/WDI1.csv", clear

drop countryname timecode
rename countrycode iso3
rename time year

rename externaldebtstocksofgnidtdoddect      wdi_extdebt_gni
rename totaldebtserviceofgnidttdsdectgn      wdi_debtserv_gni
rename gdpgrowthannualnygdpmktpkdzg          wdi_gdp_growth
rename industryincludingconstructionval      wdi_industry_share
rename manufacturingvalueaddedannualgro      wdi_manu_growth
rename gdppercapitaconstantlcunygdppcap      wdi_gdppc_const_lcu
rename gdppercapitaconstant2015usnygdpp      wdi_gdppc_const_us
rename gdpconstant2015usnygdpmktpkd          wdi_gdp_const_us
rename netodareceivedofgnidtodaodatgnzs      wdi_oda_gni
rename gdppercapitapppconstant2021inter      wdi_gdppc_ppp
rename populationdensitypeoplepersqkmof      wdi_pop_density
rename urbanpopulationoftotalpopulation      wdi_urban_pop
rename urbanpopulationgrowthannualspurb      wdi_urban_growth
rename accesstoelectricityofpopulatione      wdi_access_elec
rename fossilfuelenergyconsumptionoftot      wdi_fossil_energy
rename renewableenergyconsumptionoftota      wdi_renew_energy
rename energyintensitylevelofprimaryene      wdi_energy_intensity
rename totalnaturalresourcesrentsofgdpn      wdi_nat_res_rents
rename gdpconstantlcunygdpmktpkn             wdi_gdp_const_lcu

destring wdi_*, replace force
drop if year < 1990

save "$DATA_DIR/WDI_core.dta", replace


/*==============================================================================
  7. Additional data sources
==============================================================================*/

import delimited "$DATA_DIR/cultural_distance_country_year.csv", clear

keep if year >= 1990
rename cd   ED
rename cd_z ED_z
keep iso3 year ED ED_z

label variable ED   "Ethnic distance to government"
label variable ED_z "Ethnic distance to government, z-score"

duplicates drop iso3 year, force
save "$DATA_DIR/ethnic_distance_ready.dta", replace


import delimited "$DATA_DIR/military_spending.csv", clear

capture drop v1
destring lcu_fin_year lcu_cal_year constant_usd_2023 current_usd ///
         gdp_share per_capita gov_spending_share, replace force

keep if year >= 1997

rename lcu_fin_year       MilSpend_lcufinyear
rename constant_usd_2023  MilSpend_2023usd
rename current_usd        MilSpend_currentusd
rename gdp_share          MilSpend_gdpshare
rename per_capita         MilSpend_percapita
rename gov_spending_share MilSpend_govspendshare

duplicates drop iso3 year, force
save "$DATA_DIR/military_spending_ready.dta", replace


import excel "$DATA_DIR/Income_Group.xlsx", firstrow clear

gen Income = Incomegroup == "High income"
label variable Income "High-income country dummy"

save "$DATA_DIR/income_group_ready.dta", replace


/*==============================================================================
  8. Merge all country-year datasets
==============================================================================*/

use "$DATA_DIR/WDI_core.dta", clear

merge m:m iso3 year using "$DATA_DIR/FDI.dta", nogen
merge m:m iso3 year using "$DATA_DIR/ethnic_distance_ready.dta", nogen
merge m:m iso3 year using "$DATA_DIR/UCDP_ready.dta", nogen
merge m:m iso3 year using "$DATA_DIR/UNIDO_ready.dta", nogen
merge m:m iso3 year using "$DATA_DIR/ACLED_panel_balanced.dta", nogen
merge m:m iso3 year using "$DATA_DIR/gtd_panel_1997_2023.dta", nogen
merge m:m iso3 year using "$DATA_DIR/V_DEM_ready.dta", nogen
merge m:m iso3 year using "$DATA_DIR/Vulnerability.dta", nogen
merge m:m iso3 year using "$DATA_DIR/IRENA_RESHARE.dta", nogen
merge m:m iso3 year using "$DATA_DIR/EnvExpenditures.dta", nogen
merge m:m iso3 year using "$DATA_DIR/military_spending_ready.dta", nogen
merge m:m iso3 using "$DATA_DIR/IEA_EDGAR_CO2_1970_2024.dta", nogen

drop if missing(iso3)
duplicates drop iso3 year, force

save "$DATA_DIR/base_country_year.dta", replace


/*==============================================================================
  9. Extend panel to projection years
==============================================================================*/

use "$DATA_DIR/base_country_year.dta", clear

levelsof iso3, local(countries)

clear
set obs 76
gen year = 2025 + _n - 1
tempfile years
save `years'

clear
set obs `: word count `countries''
gen iso3 = ""

local i = 1
foreach c of local countries {
    replace iso3 = "`c'" in `i'
    local ++i
}

cross using `years'
tempfile projection_panel
save `projection_panel'

use "$DATA_DIR/base_country_year.dta", clear
append using `projection_panel'

duplicates drop iso3 year, force
drop if missing(iso3)

merge m:m iso3 using "$DATA_DIR/projected_data.dta", nogen
merge m:m iso3 using "$DATA_DIR/income_group_ready.dta", nogen

merge m:m iso2 using "$DATA_DIR/kyoto.dta"
gen dummyKyoto = _merge == 3
drop _merge

merge m:m iso3 using "$DATA_DIR/EmissionTarget.dta", nogen

drop if missing(year)
drop if year < 1990
drop if inlist(iso3, "AIR", "SEA", "ZZB", "SCG", "PSG", "SML", "CHI", "ANT")


/*==============================================================================
  10. Construct NDC target emissions and gap-to-target indicators
==============================================================================*/

replace Base_year_Second_NDC = 2005 if iso3 == "CAN"
replace Base_year_Second_NDC = 2013 if iso3 == "JPN"
replace Base_year_Second_NDC = 2010 if iso3 == "TUN"

drop if Targetinpercent_First_NDC == . ///
    & Target_in_value_GgCOeq_First_ND == . ///
    & Targetinpercent_Second_NDC == . ///
    & Target_in_value_GgCOeq_Second_N == .

bysort iso3: egen targetyearEMFirst = max(cond(year == Base_year_First_NDC, TOTAL_CO2eq, .))
bysort iso3: egen targetyearEMSecond = max(cond(year == Base_year_Second_NDC, TOTAL_CO2eq, .))

bysort iso3 (year): replace targetyearEMFirst = TOTAL_CO2eq ///
    if year == Target_year_First_NDC ///
    & GHG_target_type_First_NDC == "Baseline scenario target" ///
    & missing(targetyearEMFirst)

bysort iso3 (year): replace targetyearEMSecond = TOTAL_CO2eq ///
    if year == Target_year_Second_NDC ///
    & GHG_target_type_Second_NDC == "Baseline scenario target" ///
    & missing(targetyearEMSecond)

foreach var in targetyearEMFirst targetyearEMSecond {
    forvalues i = 1/300 {
        bysort iso3 (year): replace `var' = `var'[_n-1] if missing(`var')
        bysort iso3 (year): replace `var' = `var'[_n+1] if missing(`var')
    }
}

gen TargetEMFirst        = targetyearEMFirst  * (1 - Targetinpercent_First_NDC / 100)
gen TargetEMSecond       = targetyearEMSecond * (1 - Targetinpercent_Second_NDC / 100)
gen TargetEMFirstUncond  = targetyearEMFirst  * (1 - Unconditional_targetinpercent_ / 100)
gen TargetEMSecondUncond = targetyearEMSecond * (1 - Unconditional_targetinpercent_Se / 100)
gen TargetEMFirstCond    = targetyearEMFirst  * (1 - Conditional_targetinpercent_Fi / 100)
gen TargetEMSecondCond   = targetyearEMSecond * (1 - Conditional_targetinpercent_Se / 100)

* Manual corrections for countries whose NDC target is expressed in absolute volume.
replace TargetEMFirst = (398000 + 614000) / 2 if iso3 == "ZAF"
replace TargetEMSecond = (350000 + 420000) / 2 if iso3 == "ZAF"
replace TargetEMFirst = 483000 if iso3 == "ARG"
replace TargetEMSecond = 449000 if iso3 == "ARG"
replace TargetEMFirst = 6300 if iso3 == "BTN"
replace TargetEMSecond = 6300 if iso3 == "BTN"
replace TargetEMFirst = 52000 if iso3 == "GUY"
replace TargetEMSecond = 52000 if iso3 == "GUY"

gen GAP_FIRSTProj  = TOTAL_CO2eq - TargetEMFirst
gen GAP_SecondProj = TOTAL_CO2eq - TargetEMSecond
replace GAP_SecondProj = GAP_FIRSTProj if missing(GAP_SecondProj)

gen GAP_FIRSTProjUncond = TOTAL_CO2eq - TargetEMFirstUncond
gen GAP_SecondUncond    = TOTAL_CO2eq - TargetEMSecondUncond
gen GAP_FIRSTProjCond   = TOTAL_CO2eq - TargetEMFirstCond
gen GAP_SecondCond      = TOTAL_CO2eq - TargetEMSecondCond


/*==============================================================================
  11. EDGAR-based target emissions and gap-to-target indicators
==============================================================================*/

bysort iso3: egen targetyearEMFirstEdgar = ///
    max(cond(year == Base_year_First_NDC, EDGAR_kton_CO2eq, .))

bysort iso3: egen targetyearEMSecondEdgar = ///
    max(cond(year == Base_year_Second_NDC, EDGAR_kton_CO2eq, .))

foreach var in targetyearEMFirstEdgar targetyearEMSecondEdgar {
    forvalues i = 1/300 {
        bysort iso3 (year): replace `var' = `var'[_n-1] if missing(`var')
        bysort iso3 (year): replace `var' = `var'[_n+1] if missing(`var')
    }
}

replace targetyearEMFirstEdgar  = targetyearEMFirst  if missing(targetyearEMFirstEdgar)
replace targetyearEMSecondEdgar = targetyearEMSecond if missing(targetyearEMSecondEdgar)

gen TargetEMFirstEdgar        = targetyearEMFirstEdgar  * (1 - Targetinpercent_First_NDC / 100)
gen TargetEMSecondEdgar       = targetyearEMSecondEdgar * (1 - Targetinpercent_Second_NDC / 100)
gen TargetEMFirstUncondEdgar  = targetyearEMFirstEdgar  * (1 - Unconditional_targetinpercent_ / 100)
gen TargetEMSecondUncondEdgar = targetyearEMSecondEdgar * (1 - Unconditional_targetinpercent_Se / 100)
gen TargetEMFirstCondEdgar    = targetyearEMFirstEdgar  * (1 - Conditional_targetinpercent_Fi / 100)
gen TargetEMSecondCondEdgar   = targetyearEMSecondEdgar * (1 - Conditional_targetinpercent_Se / 100)

replace TargetEMFirstEdgar = TargetEMFirst if missing(TargetEMFirstEdgar)
replace TargetEMSecondEdgar = TargetEMSecond if missing(TargetEMSecondEdgar)

gen GAP_FIRSTEdgar = EDGAR_kton_CO2eq - TargetEMFirstEdgar
gen GAP_SecondEdgar = EDGAR_kton_CO2eq - TargetEMSecondEdgar

replace GAP_FIRSTEdgar = GAP_FIRSTProj if missing(GAP_FIRSTEdgar)
replace GAP_SecondEdgar = GAP_SecondProj if missing(GAP_SecondEdgar)

gen GAP_FIRSTEdgarPERCENT  = GAP_FIRSTEdgar / TargetEMFirstEdgar
gen GAP_SecondEdgarPERCENT = GAP_SecondEdgar / TargetEMSecondEdgar


/*==============================================================================
  12. Kyoto target indicators
==============================================================================*/

bysort iso3: egen BaseYearEMKyotoEdgar = max(cond(year == 1990, EDGAR_kton_CO2eq, .))
bysort iso3: egen BaseYearEMKyotoProj  = max(cond(year == 1990, TOTAL_CO2eq, .))

foreach var in BaseYearEMKyotoEdgar BaseYearEMKyotoProj {
    forvalues i = 1/300 {
        bysort iso3 (year): replace `var' = `var'[_n-1] if missing(`var')
        bysort iso3 (year): replace `var' = `var'[_n+1] if missing(`var')
    }
}

gen TargetEMKyotoEdgar = BaseYearEMKyotoEdgar * (1 + kyoto / 100)
gen TargetEMKyotoProj  = BaseYearEMKyotoProj  * (1 + kyoto / 100)

gen Gap_To_targetKyotoProj = TOTAL_CO2eq - TargetEMKyotoProj
gen Gap_To_targetKyotoEdgar = TOTAL_CO2eq - TargetEMKyotoEdgar
gen Gap_To_targetKyotoEdgarPercent = Gap_To_targetKyotoEdgar / TargetEMKyotoEdgar


/*==============================================================================
  13. Final transformations and estimation variables
==============================================================================*/

drop if year > 2024
drop if year < 1997

gen Conf_UCDP = 0
egen NBConf = rowtotal(conf_intra_UCDP conf_inter_UCDP conf_nonstate_UCDP)
replace Conf_UCDP = 1 if NBConf != 0

capture destring Renewable_energy_share_of_electr, replace force
capture rename Renewable_energy_share_of_electr RE_IRENA

gen GDPpc = UNGDPcos / PopulationUN
gen lnGDPpc  = log(GDPpc + 1)
gen lnGDPpc2 = lnGDPpc^2

gen ln_pop_density   = log(wdi_pop_density + 1)
gen ln_nat_res_rents = log(wdi_nat_res_rents + 1)
gen ln_FDI           = log(FDI + 1)
gen lnTrade          = log(WDI_trade_total + 1)

foreach v in FDI GDPpc wdi_urban_pop wdi_urban_growth WDI_trade_total ///
    wdi_pop_density WDI_pop_growth wdi_nat_res_rents WDI_forest_land ///
    WDI_gini WDI_armed_share_lf corr_publicsector dem_liberal {
        egen mean_`v' = mean(`v')
        replace `v' = mean_`v' if missing(`v')
        replace `v' = 0 if missing(`v')
        drop mean_`v'
}

replace protests = 0 if year == 2024 & missing(protests)

encode iso3, gen(isocode)
duplicates drop isocode year, force
xtset isocode year

gen SinhGap_To_targetKyotoEdgar = asinh(Gap_To_targetKyotoEdgar)
gen SinhGAP_FIRSTEdgar          = asinh(GAP_FIRSTEdgar)
gen SinhGAP_SecondEdgar         = asinh(GAP_SecondEdgar)
gen SinhGap_To_targetKyotoProj  = asinh(Gap_To_targetKyotoProj)
gen SinhGAP_FIRSTProj           = asinh(GAP_FIRSTProj)
gen SinhGAP_SecondProj          = asinh(GAP_SecondProj)

save "$FIN_DIR/Final_Data.dta", replace


/*==============================================================================
  14. Entropy balancing
==============================================================================*/

capture which ebalance
if _rc ssc install ebalance, replace

ebalance Conf_UCDP ///
    lnGDPpc ln_pop_density WDI_pop_growth ///
    ln_nat_res_rents WDI_forest_land WDI_gini WDI_armed_share_lf ///
    corr_publicsector dem_liberal protests, ///
    generate(eb_WUCDP) tolerance(1e-5)

ebalance conf_intra_UCDP ///
    lnGDPpc ln_pop_density WDI_pop_growth ///
    ln_nat_res_rents WDI_forest_land WDI_gini WDI_armed_share_lf ///
    corr_publicsector dem_liberal protests, ///
    generate(eb_WUCDP_Intra) tolerance(1e-5)

ebalance conf_inter_UCDP ///
    lnGDPpc ln_pop_density WDI_pop_growth ///
    ln_nat_res_rents WDI_forest_land WDI_gini WDI_armed_share_lf ///
    corr_publicsector dem_liberal protests, ///
    generate(eb_WUCDP_Inter) tolerance(1e-5)

ebalance conf_nonstate_UCDP ///
    lnGDPpc ln_pop_density WDI_pop_growth ///
    ln_nat_res_rents WDI_forest_land WDI_gini WDI_armed_share_lf ///
    corr_publicsector dem_liberal protests, ///
    generate(eb_WUCDP_NonState) tolerance(1e-5)


/*==============================================================================
  15. Main regressions
==============================================================================*/

capture which reghdfe
if _rc ssc install reghdfe, replace

capture which ftools
if _rc ssc install ftools, replace

* Kyoto period: Annex I countries before the Paris Agreement.
reghdfe SinhGap_To_targetKyotoEdgar ///
    Conf_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndMVAcosGDP ///
    wdi_urban_pop ln_pop_density WDI_pop_growth WDI_gini ///
    corr_publicsector WDI_forest_land ln_nat_res_rents ///
    [pw = eb_WUCDP] if dummyKyoto == 1 & year < 2015, ///
    absorb(isocode year) vce(cluster isocode)

* Paris period: first NDC target.
reghdfe SinhGAP_FIRSTEdgar ///
    Conf_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndVAcosGDP ///
    wdi_urban_pop ln_pop_density WDI_pop_growth WDI_gini ///
    corr_publicsector WDI_forest_land ln_nat_res_rents ///
    [pw = eb_WUCDP] if year > 2014, ///
    absorb(isocode year) vce(cluster isocode)

* Paris period: second NDC target.
reghdfe SinhGAP_SecondEdgar ///
    Conf_UCDP lnGDPpc lnGDPpc2 lnTrade ln_FDI IndVAcosGDP ///
    wdi_urban_pop ln_pop_density WDI_pop_growth WDI_gini ///
    corr_publicsector WDI_forest_land ln_nat_res_rents ///
    [pw = eb_WUCDP] if year > 2014, ///
    absorb(isocode year) vce(cluster isocode)


/*==============================================================================
  16. Save final dataset
==============================================================================*/

save "$FIN_DIR/Bestdata.dta", replace

display "Script completed successfully."
