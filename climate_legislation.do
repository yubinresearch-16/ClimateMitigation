// Change working path
cd "D:\\climate_legislation20260228"
use "D:\\climate_legislation20260228\\data.dta",replace

// Winsorization of firm-level variables
winsor2 Size Lev ROA Cash CR capital,cut(1 99)
winsor2 intensity_scope1_i intensity_scope2_i,cut(1 99)
gen lnintensity_scope1_i_w = ln(intensity_scope1_i_w)
gen lnintensity_scope2_i_w = ln(intensity_scope2_i_w)

// variables(The following are some correspondences between code and table variables)
/*lnintensity_scope1_i_w->GHG, lnintensity_scope2_i_w->GHG_2, cum_law->Law
 Size_w->Size, Lev_w->leverage, ROA_w->ROA, Cash_w->Cashflow, CR_w->Current ratio, capital_w->Capital expenditure,Urb->Urbanization,popu->population*/
global core1 "lnintensity_scope1_i_w cum_law"
global core2 "lnintensity_scope2_i_w cum_law"
global controls "Size_w Lev_w ROA_w Age Cash_w  CR_w capital_w PGDP Urb popu"

//descriptive statistics(Table S2)
logout, save(data_descriptive) word replace: ///
tabstat lnintensity_scope1_i_w lnintensity_scope2_i_w cum_law $controls ROL gees rqes lnccus_patent rc,  ///
s(N mean sd min p25 p50 p75 max ) c(s) format(%9.3f)


*******************Table 1. Baseline regressions************************************************************************

// cluster by country-year(iy)
egen iy = group(ISO3 year)

*** baseline regressions(Table 1) ***
//(1)
reghdfe $core1 $controls, absorb(ID year) vce(cluster iy ID)
est store b1
//(2)
reghdfe $core2 $controls, absorb(ID year) vce(cluster iy ID)
est store b2

esttab b1 b2 using "D:\\climate_legislation20260228\\table1.rtf",  star(* 0.1 ** 0.05 *** 0.01) b(%10.3f) ar2 nogaps


*******************Robustness checks**********************************************************************************

*** robustness checks-Alternative dependent variable measurement and changing emission data source(Table S7) ***
//(1) Direct GHG emissions per unit of assets
reghdfe lnscope1_asset_w cum_law $controls, absorb(ID year) vce(cluster iy ID) 
est store r1
//(2) Direct GHG emissions per unit of profit
reghdfe lnCE_profit_1_w cum_law $controls, absorb(ID year) vce(cluster iy ID) 
est store r2
//(3) Direct GHG emissions
reghdfe ghg_scope1_unit_w cum_law $controls, absorb(ID year) vce(cluster iy ID)
est store r3

//(4) Direct GHG emissions intensity (alternative source)
reghdfe lnasset4_intensity_scope1_w cum_law $controls, absorb(ID year) vce(cluster iy ID) 
est store r4

esttab r1 r2 r3 r4 using "D:\\climate_legislation20260228\\tables7.rtf",  star(* 0.1 ** 0.05 *** 0.01) b(%10.3f) ar2 nogaps

*** robustness checks-Varying regression model structures(Table S8) ***
//(1)
reghdfe $core1 $controls, absorb(ID year) vce(cluster ISO3)
est store r5
//(2)
reghdfe $core1 $controls, absorb(ID year) vce(cluster iy)
est store r6
//(3)
reghdfe $core1 $controls, absorb(ID year) vce(cluster ID)
est store r7
esttab r5 r6 r7 using "D:\\climate_legislation20260228\\tables8.rtf",  star(* 0.1 ** 0.05 *** 0.01) b(%10.3f) ar2 nogaps

*** robustness checks-multinational corporations and lagging effects(Table S9) ***
//(1) Eliminate multinational companies
reghdfe $core1 $controls if multination == 0, absorb(ID year) vce(cluster iy ID)
est store r8
//(2) One-year lag of law implementation
sort ID year
reghdfe lnintensity_scope1_i_w L.cum_law $controls, absorb(ID year) vce(cluster iy ID)
est store r9
//(3) Two-year lag of law implementation
reghdfe lnintensity_scope1_i_w L2.cum_law $controls, absorb(ID year) vce(cluster iy ID)
est store r10
//(4) Three-year lag of law implementation
reghdfe lnintensity_scope1_i_w L3.cum_law $controls, absorb(ID year) vce(cluster iy ID)
est store r11
esttab r8 r9 r10 r11 using "D:\\climate_legislation20260228\\tables9.rtf",  star(* 0.1 ** 0.05 *** 0.01) b(%10.3f) ar2 nogaps


***************************** Heterogeneity analysis***************************************************

*** Heterogeneity in legislation nature(Table S3/Figure 2) ***
//(1)Legislative law
reghdfe lnintensity_scope1_i_w Legislative_cumsum $controls ,absorb(ID year) vce(cluster iy ID)
est store hn1
//(2)Executive law
reghdfe lnintensity_scope1_i_w Executive_cumsum $controls ,absorb(ID year) vce(cluster iy ID)
est store hn2
//(3)Short-term law
reghdfe lnintensity_scope1_i_w short_term_impact $controls ,absorb(ID year) vce(cluster iy ID)
est store hn3
//(4)Long-term law
reghdfe lnintensity_scope1_i_w long_term_impact $controls ,absorb(ID year) vce(cluster iy ID)
est store hn4
esttab hn1 hn2 hn3 hn4 using "D:\\climate_legislation20260228\\tables3.rtf",  star(* 0.1 ** 0.05 *** 0.01) b(%10.3f) ar2 nogaps

*** Heterogeneity in legislation coverage(Table S4/Figure2) ***
//(1)environment_law
reghdfe lnintensity_scope1_i_w cum_environment_law $controls ,absorb(ID year) vce(cluster iy ID) 
est store hc1
//(2)energy_law
reghdfe lnintensity_scope1_i_w cum_energy_law $controls ,absorb(ID year) vce(cluster iy ID) 
est store hc2
//(3)economy_law
reghdfe lnintensity_scope1_i_w cum_economic_law_new $controls ,absorb(ID year) vce(cluster iy ID) 
est store hc3
esttab hc1 hc2 hc3 using "D:\\climate_legislation20260228\\tables4.rtf",  star(* 0.1 ** 0.05 *** 0.01) b(%10.3f) ar2 nogaps


****************************** Moderating effects(Table 2)*****************************************
// (1)implementation capacity
reghdfe lnintensity_scope1_i_w c.cum_law##c.ROL $controls, absorb(ID year) vce(cluster iy ID)
est store m1
// (2)government effectiveness
reghdfe lnintensity_scope1_i_w c.cum_law##c.gees $controls, absorb(ID year) vce(cluster iy ID)
est store m2
// (3)regulation quality
reghdfe lnintensity_scope1_i_w c.cum_law##c.rqes $controls, absorb(ID year) vce(cluster iy ID)
est store m3
esttab m1 m2 m3 using "D:\\climate_legislation20260228\\table2.rtf",  star(* 0.1 ** 0.05 *** 0.01) b(%10.3f) ar2 nogaps

*** Industry heterogeneity(Table S5/Figure3(a)) ***
// industry:
//            1 Communication Services 9884 
//            2 Consumer Discretionary 26418
//            3 Consumer Staples 13594
//            **4 Energy 7588
//            5 Financials 23156
//            6 Health Care 18354
//            *7 Industrials 36204
//            8 Information Technology 21560
//            *9 Materials 19796
//           10 Real Estate 14098
//           **11 Utilities 6174

//(1) Carbon intensive
reghdfe $core1 $controls ///
if industry == 4 | industry == 7 | industry == 9 | industry == 11 ///
,absorb(ID year) vce(cluster iy ID)
est store i1
//(2) Non-carbon intensive
reghdfe $core1 $controls ///
if industry == 1 | industry == 2 | industry == 3 | ///
industry == 6 | industry == 8 | industry == 10 ///
,absorb(ID year) vce(cluster ID iy)
est store i2
esttab i1 i2 using "D:\\climate_legislation20260228\\tables5_1.rtf",  star(* 0.1 ** 0.05 *** 0.01) b(%10.3f) ar2 nogaps

//(3)Energy and utilities
reghdfe $core1 $controls ///
if industry == 4 | industry == 11 ///
,absorb(ID year) vce(cluster iy ID)
est store c1 
//(4)Industrials
reghdfe $core1 $controls ///
if industry == 7  ///
,absorb(ID year) vce(cluster iy ID)
est store c2
//(5)Materials
reghdfe $core1 $controls ///
if industry == 9  ///
,absorb(ID year) vce(cluster iy ID)
est store c3
esttab c1 c2 c3 using "D:\\climate_legislation20260228\\tables5_2.rtf",  star(* 0.1 ** 0.05 *** 0.01) b(%10.3f) ar2 nogaps

//(6)Communication services
reghdfe $core1 $controls ///
if industry == 1  ///
,absorb(ID year) vce(cluster iy ID)
est store nc1
//(7)Consumer discretionary
reghdfe $core1 $controls ///
if industry == 2  ///
,absorb(ID year) vce(cluster iy ID)
est store nc2
//(8)Consumer staples
reghdfe $core1 $controls ///
if industry == 3  ///
,absorb(ID year) vce(cluster iy ID)
est store nc3
//(9)Health care
reghdfe $core1 $controls ///
if industry == 6  ///
,absorb(ID year) vce(cluster iy ID)
est store nc4
//(10)Information technology
reghdfe $core1 $controls ///
if industry == 8  ///
,absorb(ID year) vce(cluster iy ID)
est store nc5
//(11)Real estate
reghdfe $core1 $controls ///
if industry == 10  ///
,absorb(ID year) vce(cluster iy ID)
est store nc6
esttab nc1 nc2 nc3 nc4 nc5 nc6 using "D:\\climate_legislation20260228\\tables5_3.rtf",  star(* 0.1 ** 0.05 *** 0.01) b(%10.3f) ar2 nogaps

*** firm feature heterogeneity(Table S6/Figure3(b)) ***

summarize ROA_w,detail
gen ROA_ty = ""
replace ROA_ty = "large" if ROA_w >=    3.736 
replace ROA_ty = "small" if ROA_w <     3.736 
encode ROA_ty,gen(ROA_type)
label list ROA_type

summarize Age,detail
gen Age_ty = ""
replace Age_ty = "large" if Age >=  3.496508
replace Age_ty = "small" if Age <   3.496508
encode Age_ty,gen(Age_type)
label list Age_type
codebook Age_type

//(1)Firms with strong profitability
reghdfe $core1 $controls ///
if ROA_type == 1 ///
,absorb(ID year) vce(cluster iy ID) 
est store roa1
//(2)Firms with weak profitability
reghdfe $core1 $controls ///
if ROA_type == 2 ///
,absorb(ID year) vce(cluster iy ID) 
est store roa2

// Permutation test
codebook ROA_type
gen ROA_p = .
replace ROA_p = 1 if ROA_type == 1
replace ROA_p = 0 if ROA_type == 2
codebook ROA_p
bdiff,group(ROA_p) model (reghdfe $core1 $controls, absorb(ID year) cluster(ID iy)) bs reps(1000) 

//(3)Mature firms
reghdfe $core1 $controls ///
if Age_type == 1 ///
,absorb(ID year) vce(cluster iy ID)
est store age1
//(4)Young firms
reghdfe $core1 $controls ///
if Age_type == 2 ///
,absorb(ID year) vce(cluster iy ID)
est store age2
esttab roa1 roa2 age1 age2 using "D:\\climate_legislation20260228\\tables6.rtf",  star(* 0.1 ** 0.05 *** 0.01) b(%10.3f) ar2 nogaps

// Permutation test
codebook Age_type
gen Age_p = .
replace Age_p = 1 if Age_type == 1
replace Age_p = 0 if Age_type == 2
codebook Age_p
bdiff,group(Age_p) model (reghdfe $core1 $controls, absorb(ID year) cluster(ID iy)) bs reps(1000) 

 
******************************Mechanism analysis(Table S10)*********************************************
//(1)CCS technical innovation
reghdfe lnccus_patent cum_law $controls ///
,absorb(ID year) vce(cluster iy ID)
est store e1
//(2)Renewable energy consumption
reghdfe rc cum_law $controls ///
,absorb(ID year) vce(cluster iy ID) 
est store e2
esttab e1 e2 using "D:\\climate_legislation20260228\\table3.rtf",  star(* 0.1 ** 0.05 *** 0.01) b(%10.3f) ar2 nogaps

*****************************Mean comparison(Table S10)************************************************
// Comparison of green innovation under high and low level of mitigation legislation(Table S10)
gen law_ty = ""
replace law_ty = "high" if cum_law > 8
replace law_ty = "low" if cum_law <= 8
encode law_ty, gen(law_type)
codebook law_type

asdoc ttest green_patent, by(law_type)  unequal
asdoc ttest energy_storage_patent, by(law_type)  unequal
asdoc ttest renewable_energy_patent, by(law_type)  unequal
asdoc ttest sustainable_energy_patent, by(law_type)  unequal


