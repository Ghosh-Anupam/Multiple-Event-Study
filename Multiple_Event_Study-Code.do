* Creating Treatment Indicators
bys fips year: gen Minor_Hurr =  inrange(Wind_Adjusted, 64, 95) & year >= 1990 & year <= 2010 // The treatment indicators switches on every time a county is treated
bys fips year: gen Major_Hurr = inrange(Wind_Adjusted, 95.01, 999) & year >= 1990 & year <= 2010

* Creating leads and lags
local vars  "Minor_Hurr Major_Hurr" /// Main Regressors

// If you wish to not bin your event dummies into two-year bins you would need to use all the ten lags and leads
foreach var of local vars {
    // generating lags and leads for each variable
    forvalues j = 1/10 {
        gen L`j'`var' = L`j'.`var'
        gen F`j'`var' = F`j'.`var'
    }
	

    // Calculating maximum of lags for each pair of years
    forvalues i = 1(2)9 {
        local j = `i' + 1
        egen `var'_L`i'_`j' = rowmax(L`i'`var' L`j'`var')
        replace `var'_L`i'_`j' = 0 if missing(`var'_L`i'_`j')
    }

    // Calculating maximum of leads for each pair of years
    forvalues i = 1(2)9 {
        local j = `i' + 1
        egen `var'_F`i'_`j' = rowmax(F`i'`var' F`j'`var')
        replace `var'_F`i'_`j' = 0 if missing(`var'_F`i'_`j')
    }

    // Calculating row maximum for specific ranges
	egen `var'5_10 = rowmax(`var'_L5_6 `var'_L7_8 `var'_L9_10)
	egen `var'1_4 = rowmax( `var'_L1_2 `var'_L3_4 )
	egen `var'1_10 = rowmax(`var'_L1_2 `var'_L3_4 `var'_L5_6 `var'_L7_8 `var'_L9_10)
	*
}

* Defining Globals
gl lags1 "Minor_Hurr_L1_2 Minor_Hurr_L3_4 Minor_Hurr_L5_6 Minor_Hurr_L7_8 Minor_Hurr_L9_10"
gl leads1 "Minor_Hurr_F9_10 Minor_Hurr_F7_8 Minor_Hurr_F5_6 Minor_Hurr_F3_4 Minor_Hurr_F1_2"
*
gl lags2 "Major_Hurr_L1_2 Major_Hurr_L3_4 Major_Hurr_L5_6 Major_Hurr_L7_8 Major_Hurr_L9_10"
gl leads2 "Major_Hurr_F9_10 Major_Hurr_F7_8 Major_Hurr_F5_6 Major_Hurr_F3_4 Major_Hurr_F1_2"

* Implementing Multiple Event Study and Saving Estimates
local vars "var1 var2" // Choose your dependent variables
foreach x of local vars {
    use "$path0/Sample4_Ready.dta", clear
    replace Minor_Hurr_F1_2 = 0
    qui reghdfe `x' $leads1 Minor_Hurr $lags1 , /// // Specify your model
        absorb(i.fips i.year ///
        i.year#c.Share_Police_1980 ///
        i.year#c.Share_IndexCrime_1980 ///
        i.year#c.Share_Black_1980 ///
        i.year#c.Share_Male_1980 ///
        i.year#c.Share_YoungNoHS_1980 ///
        i.year#c.Share_Unemp_1980 ///
        i.year#c.Share_BPL_1980 ///
        i.year#c.Log_Pop_Density_1980 ///
        i.year#c.Log_CoastDist_1980 ///
        i.year#c.Log_AvgWages_1980) ///
        vce(cluster fips)
    
    foreach var in $leads1 Minor_Hurr $lags1 {
        scalar `var' = _b[`var']
        scalar se_`var' = _se[`var']
        scalar low_`var' = `var' - invttail(e(df_r), 0.025) * se_`var'
        scalar high_`var' = `var' + invttail(e(df_r), 0.025) * se_`var'
    }
    scalar Minor_Hurr_F1_2 = 0
    scalar se_Minor_Hurr_F1_2 = 0
    scalar low_Minor_Hurr_F1_2 = 0
    scalar high_Minor_Hurr_F1_2 = 0
    
    clear
    set obs 11
    gen t = _n - 6
    local tvals  0 1 2 3 4 5 -1 -2 -3 -4 -5
    local minor_vars Minor_Hurr Minor_Hurr_L1_2 Minor_Hurr_L3_4 ///
                     Minor_Hurr_L5_6 Minor_Hurr_L7_8 Minor_Hurr_L9_10 ///
                     Minor_Hurr_F1_2 Minor_Hurr_F3_4 Minor_Hurr_F5_6 ///
                     Minor_Hurr_F7_8 Minor_Hurr_F9_10
    
    gen b1 = .
    gen se1 = .
    gen low1 = .
    gen high1 = .
    
    forvalues k = 1/11 {
        local tval : word `k' of `tvals'
        local minor_var : word `k' of `minor_vars'
        replace b1 = `minor_var' if t == `tval'
        replace se1 = se_`minor_var' if t == `tval'
        replace low1 = low_`minor_var' if t == `tval'
        replace high1 = high_`minor_var' if t == `tval'
    }
    replace t = t * 2
    save "$path4B/MinorHurr_`x'_Estimates.dta", replace // You must pre-define the path in the globals
    
    use "$path0/Sample4_Ready.dta", clear
    replace Major_Hurr_F1_2 = 0
    qui reghdfe `x' $leads2 Major_Hurr $lags2 , ///
        absorb(i.fips i.year ///
        i.year#c.Share_Police_1980 ///
        i.year#c.Share_IndexCrime_1980 ///
        i.year#c.Share_Black_1980 ///
        i.year#c.Share_Male_1980 ///
        i.year#c.Share_YoungNoHS_1980 ///
        i.year#c.Share_Unemp_1980 ///
        i.year#c.Share_BPL_1980 ///
        i.year#c.Log_Pop_Density_1980 ///
        i.year#c.Log_CoastDist_1980 ///
        i.year#c.Log_AvgWages_1980) ///
        vce(cluster fips)
    
    foreach var in $leads2 Major_Hurr $lags2 {
        scalar `var' = _b[`var']
        scalar se_`var' = _se[`var']
        scalar low_`var' = `var' - invttail(e(df_r), 0.025) * se_`var'
        scalar high_`var' = `var' + invttail(e(df_r), 0.025) * se_`var'
    }
    scalar Major_Hurr_F1_2 = 0
    scalar se_Major_Hurr_F1_2 = 0
    scalar low_Major_Hurr_F1_2 = 0
    scalar high_Major_Hurr_F1_2 = 0
    
    clear
    set obs 11
    gen t = _n - 6
    local tvals  0 1 2 3 4 5 -1 -2 -3 -4 -5
    local major_vars Major_Hurr Major_Hurr_L1_2 Major_Hurr_L3_4 ///
                     Major_Hurr_L5_6 Major_Hurr_L7_8 Major_Hurr_L9_10 ///
                     Major_Hurr_F1_2 Major_Hurr_F3_4 Major_Hurr_F5_6 ///
                     Major_Hurr_F7_8 Major_Hurr_F9_10
    
    gen b2 = .
    gen se2 = .
    gen low2 = .
    gen high2 = .
    
    forvalues k = 1/11 {
        local tval : word `k' of `tvals'
        local major_var : word `k' of `major_vars'
        replace b2 = `major_var' if t == `tval'
        replace se2 = se_`major_var' if t == `tval'
        replace low2 = low_`major_var' if t == `tval'
        replace high2 = high_`major_var' if t == `tval'
    }
    replace t = t * 2
    save "$path/MajorHurr_`x'_Estimates.dta", replace // You must pre-define the path in the globals
************************************************************   
    use "$path/MinorHurr_`x'_Estimates.dta", clear
    merge 1:1 t using "$path/MajorHurr_`x'_Estimates.dta", nogenerate
    save "$path/EventStudy_`x'_Estimates.dta", replace
}

* Creating an Event-Study Plot
local vars "var1 var2"
local i = 1
foreach x of local vars{
use "$path/EventStudy_`x'_Estimates.dta", clear
*

g t1 = t-0.225 // Styling adjustments made to have enough space between two plots
g t2 = t+0.225 
*
forvalues i=1/2{
drop high`i' low`i'
g high`i' = b`i'+se`i'*1.96 // Creating 95% CIs
g low`i' = b`i'-se`i'*1.96
}
*
twoway ( ///
rcap high1 low1 t1, lcolor(gs11%50) lwidth(medium)) ///
(connected b1 t1, sort lpattern(longdash) lcolor("225 115 102") /// You can choose your own color and styling
lwidth(medium) msymbol(diamond) msize(medium) mcolor("225 115 102")) ///
(rcap high2 low2 t2, lcolor(gs11%50)  lwidth(medium)) ///
(connected b2 t2, sort lpattern(solid)  lcolor("141 14 14") ///
lwidth(medium) msymbol(circle) msize(medium) mcolor("141 14 14")), ///
xline(-0.65, lcolor(gs0) lpattern(dash)) ///
yline(0, lcolor(gs7) lwidth(medium) lpattern(dash)) ///
ytitle("Coefficient") xtitle(" ") ///
xscale(lc(gs15)) yscale(lc(gs15)) ///
ylabel(, nogrid) ///
legend(order(2 "Minor Hurricane" 4 "Major Hurricane") ///
ring(1) col(2) size(medium) nobox region(lstyle(none))) ///
graphregion(color(white)) ///
plotregion(lstyle(solid) lcolor(gs15))
graph export "$path/`x'.png", replace
}