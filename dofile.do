***************************************************Initialize*********************************************************************
**********************************************************************************************************************************
//Convert the string to a numeric variable
use "data.dta",clear
encode industry,gen(ind)
encode province,gen(procode)
encode city,gen(citycode)
encode owner,gen(ownercode)
//Descriptive statistics of main variables
sum2docx dc tb lnage revenue_ratio roa ownercode equity_ratio lnsize hhi using Table2_sum02.docx, replace stats(N mean(%9.4g)  sd min  max) 
//Correlation analysis
asdoc pwcorr dc tb lnage roa lnsize ownercode revenue_ratio equity_ratio hhi,star(all) nonum replace
***************************************************Baseline Regression Analysis***************************************************
**********************************************************************************************************************************
reghdfe dc tb lnage roa, a(id year ind##year citycode##year) vce(cluster citycode)
est store r1
reghdfe dc tb lnage roa revenue_ratio, a(id year ind##year citycode##year) vce(cluster citycode id)
est store r2
reghdfe dc tb lnage roa revenue_ratio lnsize equity_ratio hhi, a(id year ind##year citycode##year)vce(cluster  citycode id)
est store r3
reghdfe dc tb lnage roa revenue_ratio lnsize if inlist(year,2008,2009,2010)==0, a(id year ind##year citycode##year) vce(cluster citycode id)
est store r4
reghdfe dc tb lnage roa revenue_ratio lnsize equity_ratio if inlist(year,2008,2009,2010)==0, a(id year ind##year citycode##year) vce(cluster citycode)
est store r5
reghdfe dc tb lnage roa revenue_ratio lnsize equity_ratio hhi if inlist(year,2008,2009,2010)==0, a(id year ind##year citycode##year)vce(cluster  citycode id)
est store r6
outreg2 [r1 r2 r3 r4 r5 r6] using table1, word dec(4) e(F) replace
***************************************************Robustness Checks**************************************************************
**********************************************************************************************************************************
//Replace the dependent variable
reghdfe dc tb lnage roa revenue_ratio lnsize equity_ratio if inlist(year,2008,2009,2010)==0, a(id year ind##year citycode##year) vce(cluster citycode id)
est store r1
reghdfe dc_in tb lnage roa revenue_ratio lnsize equity_ratio if inlist(year,2008,2009,2010)==0, a(id year ind##year citycode##year) vce(cluster citycode id)
est store r2
reghdfe dc_out tb lnage roa revenue_ratio lnsize equity_ratio if inlist(year,2008,2009,2010)==0, a(id year ind##year citycode##year) vce(cluster citycode id)
est store r3
outreg2 [r1 r2 r3] using table2, word dec(4) e(F) replace
//Change regression samples
//Nearest match 1:2
psmatch2 lnage roa revenue_ratio lnsize,outcome(dc) n(2)
pstest,both
reghdfe dc tb lnage roa revenue_ratio lnsize  if _weight!=., a(id year ind##year citycode##year) vce(cluster citycode id) 
est store r1
//Nearest match 1:5
psmatch2 lnage roa revenue_ratio lnsize,outcome(dc) n(5)
pstest,both
reghdfe dc tb lnage roa revenue_ratio lnsize  if _weight!=., a(id year ind##year citycode##year) vce(cluster citycode id)
est store r2
//Remove outliers: financial crisis (2008)
reghdfe dc tb lnage roa revenue_ratio lnsize  if inlist(year,2008,2009,2010)==0, a(id year ind##year citycode##year) vce(cluster citycode id) 
est store r3
//Remove outliers: covid_19
reghdfe dc tb lnage roa revenue_ratio lnsize  if inlist(year,2008,2009,2010,2020,2021,2022)==0, a(id year ind##year citycode##year) vce(cluster citycode id)
est store r4
outreg2 [r1 r2 r3 r4] using table3, word dec(4) e(F) replace
//Eliminate other policy interference
//Controllvariables 
global Control "lnage roa revenue_ratio lnsize equity_ratio hhi"
//Pilot projects for supply chain innovation and application: ppscia_city
reghdfe dc tb ppscia_city $Control if inlist(year,2008,2009,2010)==0, a(id year ind##year citycode##year) vce(cluster citycode id) 
est sto r1
//Pilot projects for supply chain innovation and application: ppscia_enterprise
reghdfe dc tb ppscia_enterprise $Control if inlist(year,2008,2009,2010)==0, a(id year ind##year citycode##year) vce(cluster citycode id) 
est sto r2
//Digital Transformation: dt
reghdfe dc tb dt $Control if inlist(year,2008,2009,2010)==0, a(id year ind##year citycode##year) vce(cluster citycode id) 
est sto r3
//Smart manufacturing pilot policy: smpp
reghdfe dc tb smpp $Control if inlist(year,2008,2009,2010)==0, a(id year ind##year citycode##year) vce(cluster citycode id) 
est sto r4
outreg2 [r1 r2 r3 r4] using table4, word dec(4) e(F) replace
//Controlled variables
global Control "lnage roa revenue_ratio lnsize equity_ratio hhi"
//Annual trade protectionism-related word frequency in the same industry
sort ind year
by ind year : egen ind_sum = sum(tb)
sort ind year
by ind year: egen ind_dis = mean(min_distance)
sort id year
by id year:egen id_mean=mean(tb)
gen iv1=id_mean*ind_sum
gen iv2= tb * ind_dis
//2SLS_iv
ivreghdfe dc (tb=iv1) $Control if inlist(year,2008,2009,2010)==0, a(id year ind##year citycode##year) vce(cluster citycode id) 
est sto IV1
ivreghdfe dc (tb=iv2) $Control if inlist(year,2008,2009,2010)==0, a(id year ind##year citycode##year) vce(cluster citycode id) 
est sto IV2
ivreghdfe dc (tb=iv1 iv2) $Control if inlist(year,2008,2009,2010)==0, a(id year ind##year citycode##year) vce(cluster citycode id) 
est sto IV3
//Endogenous test
reghdfe tb iv1 $Control if inlist(year,2008,2009,2010)==0, a(id year ind##year citycode##year) vce(cluster citycode id)  
est sto iv11
reghdfe tb iv2 $Control if inlist(year,2008,2009,2010)==0, a(id year ind##year citycode##year) vce(cluster citycode id)  
est sto iv12
reghdfe tb iv1 iv2 $Control if inlist(year,2008,2009,2010)==0, a(id year ind##year citycode##year) vce(cluster citycode id)  
est sto iv13
outreg2 [IV1 IV2 IV3 iv11 iv12 iv13] using table5, word dec(4) e(F) replace
***************************************************Heterogeneity Analysis*********************************************************
**********************************************************************************************************************************
//Controll variables
egen hhi_med = median( hhi )
global Control "lnage roa revenue_ratio lnsize equity_ratio hhi"
//Distinguish enterprise characteristics.
//Was it profitable: yes
reghdfe dc tb $Control if (inlist(year,2008,2009,2010)==0) & (profit > 0), a(id year ind##year citycode##year) vce(cluster citycode id) 
est store r1
//Was it profitable: no
reghdfe dc tb $Control if (inlist(year,2008,2009,2010)==0) & (profit <= 0), a(id year ind##year citycode##year) vce(cluster citycode id) 
est store r2
//Organization type
//State-owned: yes
reghdfe dc tb $Control if (inlist(year,2008,2009,2010)==0) & (ownercode==2), a(id year ind##year citycode##year) vce(cluster citycode id) 
est store r3
//State-owned: no
reghdfe dc tb $Control if (inlist(year,2008,2009,2010)==0) & (ownercode!=2), a(id year ind##year citycode##year) vce(cluster citycode id)
est store r4
//Supply chain concentration (hhi)
//high level
reghdfe dc tb $Control if (inlist(year,2008,2009,2010)==0) & (hhi >= hhi_med), a(id year ind##year citycode##year) vce(cluster citycode id)
est store r5
//low level
reghdfe dc tb $Control if (inlist(year,2008,2009,2010)==0) & (hhi < hhi_med), a(id year ind##year citycode##year) vce(cluster citycode id)
est store r6
//Is there overseas business
//yes
reghdfe dc tb $Control if (inlist(year,2008,2009,2010)==0) & (outsea==1), a(id year ind##year citycode##year) vce(cluster citycode id) 
est store r7
//no
reghdfe dc tb $Control if (inlist(year,2008,2009,2010)==0) & (outsea==0), a(id year ind##year citycode##year) vce(cluster citycode id) 
est store r8
outreg2 [r1 r2 r3 r4 r5 r6 r7 r8] using table7, word dec(4) e(F) replace
//Controll variables
global Control "lnage roa revenue_ratio lnsize equity_ratio hhi"
//Distinguish industry characteristics.
//non-manufacturing industry 
reghdfe dc tb $Control if (inlist(year,2008,2009,2010)==0) & (indgap==0), a(id year ind##year citycode##year) vce(cluster citycode id)  
est store r1
//manufacturing industry
reghdfe dc tb $Control if (inlist(year,2008,2009,2010)==0) & (indgap!=0), a(id year ind##year citycode##year) vce(cluster citycode id)  
est store r2
//Equipment manufacturing
reghdfe dc tb $Control if (inlist(year,2008,2009,2010)==0) & (indgap==2), a(id year ind##year citycode##year) vce(cluster citycode id)  
est store r3
outreg2 [r1 r2 r3] using table8, word dec(4) e(F) replace
*****************************************Mechanism Analysis and Moderating Effects************************************************
**********************************************************************************************************************************
//Controll variables
egen var1_centered = std(tb),mean(0)  
egen var2_centered = std(hhi),mean(0) 
generate interaction_hhi = var1_centered * var2_centered
global Control "lnage roa revenue_ratio lnsize equity_ratio hhi"
//Baseline Regression Analysis
reghdfe dc tb $Control if inlist(year,2008,2009,2010)==0, a(id year ind##year citycode##year) vce(cluster citycode id)  
est sto i0
//Mechanism Analysis: Information Asymmetry tb->asy
reghdfe asy tb $Control if inlist(year,2008,2009,2010)==0, a(id year ind##year citycode##year) vce(cluster citycode id)  
est sto i1
//Mechanism Analysis: Information Asymmetry tb,asy->dc
reghdfe dc tb asy $Control if inlist(year,2008,2009,2010)==0, a(id year ind##year citycode##year) vce(cluster citycode id)  
est sto i2
//Moderating Effects: Supply chain concentration (hhi) tb->hhi
reghdfe interaction_hhi tb $Control if inlist(year,2008,2009,2010)==0, a(id year ind##year citycode##year) vce(cluster citycode id)
est sto i3
//Moderating Effects: Supply chain concentration (hhi) tb,hhi->dc
reghdfe dc tb interaction_hhi $Control if inlist(year,2008,2009,2010)==0, a(id year ind##year citycode##year) vce(cluster citycode id) 
est sto i4
//Moderating Effects: Operating Profit tb->revenue_ratio
reghdfe revenue_ratio tb $Control if inlist(year,2008,2009,2010)==0, a(id year ind##year citycode##year) vce(cluster citycode id)
est sto i5
//Moderating Effects: Operating Profit tb,revenue_ratio->dc
reghdfe dc tb revenue_ratio $Control if inlist(year,2008,2009,2010)==0, a(id year ind##year citycode##year) vce(cluster citycode id) 
est sto i6
outreg2 [i0 i1 i2 i3 i4 i5 i6] using table9, word dec(4) e(F) replace
***************************************************Further Analyses***************************************************************
**********************************************************************************************************************************
//Information Asymmetry 
//non-manufacturing industry 
reghdfe dc tb asy1 $Control if (inlist(year,2008,2009,2010)==0) & (indgap==0), a(id year ind##year citycode##year) vce(cluster citycode id) 
est store r1
//manufacturing industry 
reghdfe dc tb asy1 $Control if (inlist(year,2008,2009,2010)==0) & (indgap!=0), a(id year ind##year citycode##year) vce(cluster citycode id) 
est store r2
//Equipment manufacturing
reghdfe dc tb asy1 $Control if (inlist(year,2008,2009,2010)==0) & (indgap==2), a(id year ind##year citycode##year) vce(cluster citycode id) 
est store r3
//Is there overseas business
//yes
reghdfe dc tb asy1 $Control if (inlist(year,2008,2009,2010)==0) & (outsea==1), a(id year ind##year citycode##year) vce(cluster citycode id) 
est store y1
//no
reghdfe dc tb asy1 $Control if (inlist(year,2008,2009,2010)==0) & (outsea!=1), a(id year ind##year citycode##year) vce(cluster citycode id) 
est store y2
outreg2 [r1 r2 r3 y1 y2] using table10, word dec(4) e(F) replace
//Revenue_ratio
//no-manufacturing industry 
reghdfe dc tb revenue_ratio $Control if (inlist(year,2008,2009,2010)==0) & (indgap==0), a(id year ind##year citycode##year) vce(cluster citycode id) 
est store r1
//manufacturing industry 
reghdfe dc tb revenue_ratio $Control if (inlist(year,2008,2009,2010)==0) & (indgap!=0), a(id year ind##year citycode##year) vce(cluster citycode id) 
est store r2
//Equipment manufacturing
reghdfe dc tb revenue_ratio $Control if (inlist(year,2008,2009,2010)==0) & (indgap==2), a(id year ind##year citycode##year) vce(cluster citycode id) 
est store r3
//Is there overseas business
//yes
reghdfe dc tb revenue_ratio $Control if (inlist(year,2008,2009,2010)==0) & (outsea==1), a(id year ind##year citycode##year) vce(cluster citycode id) 
est store y1
//no
reghdfe dc tb revenue_ratio $Control if (inlist(year,2008,2009,2010)==0) & (outsea!=1), a(id year ind##year citycode##year) vce(cluster citycode id) 
est store y2
outreg2 [r1 r2 r3 y1 y2] using table11, word dec(4) e(F) replace
//Supply chain concentration (hhi)
//non-manufacturing industry 
reghdfe dc tb interaction_hhi $Control if (inlist(year,2008,2009,2010)==0) & (indgap==0), a(id year ind##year citycode##year) vce(cluster citycode id) 
est store r1
//manufacturing industry 
reghdfe dc tb interaction_hhi $Control if (inlist(year,2008,2009,2010)==0) & (indgap!=0), a(id year ind##year citycode##year) vce(cluster citycode id) 
est store r2
//Equipment manufacturing
reghdfe dc tb interaction_hhi $Control if (inlist(year,2008,2009,2010)==0) & (indgap==2), a(id year ind##year citycode##year) vce(cluster citycode id) 
est store r3
//Is there overseas business
//yes
reghdfe dc tb interaction_hhi $Control if (inlist(year,2008,2009,2010)==0) & (outsea==1), a(id year ind##year citycode##year) vce(cluster citycode id) 
est store y1
//no
reghdfe dc tb interaction_hhi $Control if (inlist(year,2008,2009,2010)==0) & (outsea!=1), a(id year ind##year citycode##year) vce(cluster citycode id) 
est store y2
outreg2 [r1 r2 r3 y1 y2] using table12, word dec(4) e(F) replace

//that's all, thank you!