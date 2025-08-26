*Project: gestational diabetes do-file
*Created by: Agnes, on May 29, 2025
*Last updated by: Agnes, on June 18, 2025
*======================================================================

*1) Creating working directory
*-------------------------------
global thedir "C:\Users\Agnes\Documents\Stata training\Gestational diabetes data"

*2) loading the dataset
*----------------------

	* 2.1) Importing data from Excel
	*---------------------------------
import excel "$thedir\0.raw_data\GestationalDiabetesS_DATA_LABELS_2025-05-28_REVISED FOR AND PAYMENT.xlsx", sheet("GestationalDiabetesS_DATA_L (2") firstrow case(lower) clear

	*2.2) Viewing data using the browse command
	*------------------------------------------
	browse
	
	*2.3) Creating a numeric variable from a text/string variables
	*--------------------------------------------------------------
	*1) Marital_status
	*------------------
	generate marital_status=.
	label variable marital_status "Marital status"
	order maritalstatus marital_status, before (levelofeducation)
	
	* replacing numerical variables with their own meaning
	*------------------------------------------------------
	replace marital_status=1 if maritalstatus=="Single"
	replace marital_status=2 if maritalstatus=="Married/ Uwasezeranye"
	replace marital_status=3 if maritalstatus=="Cohabitation/ ababana   batarasezeranye"
	replace marital_status=4 if maritalstatus=="Divorced/separated/ Uwatandukanye"
	replace marital_status=5 if maritalstatus=="widow(er)/Narapfakaye"
	
	*naming our numerical variables the way I want them to appear in dataset
	*----------------------------------------------------------------------
	label define mar_status 1 "Single"  2 "Married" 3 "Cohabitation" 4 "Divorced" 5 "Widow(er)"
	label value marital_status mar_status
	
	*2)Level of education
	*---------------------
	generate education_level=.
	label variable education_level "Level of education"
	order levelofeducation education_level, before(occupation)
	
	replace education_level=0 if levelofeducation=="None"
	replace education_level=1 if levelofeducation=="Primary"
	replace education_level=2 if levelofeducation=="Secondary"
	replace education_level=3 if levelofeducation=="BA or higher"
	
	
	label define ed_level 0 "None" 1 "Primary" 2 "Secondary" 3 "BA or higher"
	label value education_level ed_level
	
	    *3) occupation
		*----------------
		generate occupation_cat=.
		label variable occupation_cat "Occupation category"
		order occupation occupation_cat, before(typeofinsurance)
		
		replace occupation_cat=0 if occupation== "None"
		replace occupation_cat=1 if occupation== "Student"
		replace occupation_cat=2 if occupation== "Farmer"
		replace occupation_cat=3 if occupation== "Self employed or own business"
		replace occupation_cat=4 if occupation== "Employed by other (Public, private sector)"
		
		label define occuptn 0 "None" 1 "Student" 2 "Farmer" 3 "Self employed or own business" 4 "Employed by other (Public, private sector)"
		label value occupation_cat occuptn
		
		*4)Insurance
		*------------
		generate insurance_type=.
		label variable insurance_type "Type of Insurance"
		order typeofinsurance insurance_type, before(districtofresidence)
		
		replace insurance_type=0 if typeofinsurance == "None"
		replace insurance_type=1 if typeofinsurance == "Mituelle"
		replace insurance_type=2 if typeofinsurance == "Private"
		
		label define insurancetype 0 "None" 1 "Mituelle" 2 "Private"
		label value insurance_type insurancetype
		
		*5)District
		*-----------
		generate home_district=.
		label variable home_district "Home district"
		order districtofresidence home_district, before(specifythenameoftheotherd)
		
		replace home_district = 1 if districtofresidence== "Kirehe"
		replace home_district = 2 if districtofresidence== "Other"
		
		label define dstrct 1 "Kirehe" 2 "Other"
		label value home_district dstrct 
	
	    
	    *Converting data that was entered as text(string) variables into numeric variables.
		*----------------------------------------------------------------------------------
			
	    label define yesno 1 "Yes" 0 "No"
			
		foreach var of varlist basedonrandomorfastingblood varicoseveins fetalmovements{
			replace `var'="0" if `var'=="No"
			replace `var'="1" if `var'=="Yes"
			destring `var', replace
			label value `var' yesno	
		}
		
		foreach var of varlist wabawowecyangwauwomwabyaran umuvudukowamarasohypetension indwarayumuvudukomwinshiwam malariyaigiheutwite gucikagukomerekamumyanyayib indwarayokujojobainkaricg infectionyahobakubazeubyara ifumbiyigisyocyohasipelvic diyabeteigiheutwitegestation indwarayokubyimbaumutimamugi indwarayokubyimbaumutimanyum kubyaraumwanauvukanyeubunini igicuri umuvudukomwinshiwamaraso diyabete asima epatiteiterwanavirus uburwayibwimpyiko wigezeubagwautarikubyara indwarayumutima wabawarigezeukorerwaihohoterw wabahariimitiyokwamugangaw wabaunywaitabidoyousmoke wabaunywainzogadoyoudrink ukundagukoreshaimitiyakinyar {
			replace `var'="0" if `var'=="Oya"
			replace `var'="1" if `var'=="Yego"
			destring `var', replace
			label value `var' yesno	
		}
		
			
		foreach var of varlist lowerlimbedema doyouhaveanycomplaintstoday{
			replace `var'="0" if `var'=="No"
			replace `var'="1" if `var'=="Yes"
			destring `var', replace
			label value `var' yesno	
		}
		
		label define uncheckedchecked 1 "Yes" 0 "No"
			
		foreach bb of varlist niubuhebwokowakoreshejecho aj ak al am an ao ap nibawarahohoteweniirihehoho bl bm niubuhebufashacyangwaubutaba bp bq br bs ifyeswhichonechoicefever ifyeswhichonechoicesever ifyeswhichonechoiceabnor ifyeswhichonechoicelombo ifyeswhichonechoiceepiga ifyeswhichonechoicevomit ifyeswhichonechoicereduc ifyeswhichonechoicevagin ifyeswhichonechoicedysur ifyeswhichonechoiceincre ifyeswhichonechoiceexces ifyeswhichonechoicelower ifyeswhichonechoiceshort ifyeswhichonechoicechest ifyeswhichonechoiceheada ifyeswhichonechoiceblurr ifyeswhichonechoicehemat ifyeswhichonechoiceother indicatewhichinterventionwas dt du findingschoicediabetesmelli findingschoicegestationaldi findingschoicegestationalhy findingschoicepreeclampsia findingschoicechronichtn findingschoiceprepartumcmp findingschoicerheumatichear findingschoiceother   {
			replace `bb'="0" if `bb'=="Unchecked"
			replace `bb'="1" if `bb'=="Checked"
			destring `bb', replace
			label value `bb' uncheckedchecked	
		}
		
		foreach bb of varlist dd {
			replace `bb'="0" if `bb'=="Unchecked"
			replace `bb'="1" if `bb'=="Checked"
			destring `bb', replace
			label value `bb' uncheckedchecked	
		}
		
		label define completeincompleteunverfied 1 "Complete" 0 "Unverified" 2 "Incomplete"
		
		foreach var of varlist by{
			replace `var'="0" if `var'=="Unverified"
			replace `var'="1" if `var'=="Complete"
			replace `var'="2" if `var'=="Incomplete"
			destring `var', replace
			label value `var' completeincompleteunverfied	
		}
		
		foreach var of varlist es{
			replace `var'="0" if `var'=="Unverified"
			replace `var'="1" if `var'=="Complete"
			replace `var'="2" if `var'=="Incomplete"
			destring `var', replace
			label value `var' completeincompleteunverfied	
		}
		
		foreach var of varlist complete{
			replace `var'="0" if `var'=="Unverified"
			replace `var'="1" if `var'=="Complete"
			replace `var'="2" if `var'=="Incomplete"
			destring `var', replace
			label value `var' completeincompleteunverfied	
		}
		
		
		*Duplicating variable values for the same record ID
        *---------------------------------------------------
		sort recordid participantslastname
		
		 foreach var of varlist participantslastname participantsfirstname{
		 	bysort recordid (`var'): replace `var' = `var'[_N]
		 }
		 
		 foreach var of varlist repeatinstrument nameofhc maritalstatus levelofeducation occupation typeofinsurance districtofresidence ///
		 sector village phonenumber complete{
		 	bysort recordid (`var'): replace `var' = `var'[_N]
		 }
		
		foreach var of varlist niyihemitiyokwamugangawany{
			bysort recordid (`var'): replace `var' = `var'[_N]
		}
		
		foreach var of varlist repeatinstance{
			bysort recordid (`var'): replace `var' = `var'[1]
		}
		
		foreach var of varlist birthdate ageifbirthdateisunknow marital_status education_level occupation_cat insurance_type ///
		home_district dateoffirstancconsultation todaysdate numberofpreviouspregnancyg numberoflivebirthparity numberofmiscarriage ///
		dateoflastmenstrualperiod estimateddateofdeliveryedd wabawowecyangwauwomwabyaran niubuhebwokowakoreshejecho aj ak al am an ///
		ao ap umuvudukowamarasohypetension indwarayumuvudukomwinshiwam malariyaigiheutwite gucikagukomerekamumyanyayib indwarayokujojobainkaricg ///
		infectionyahobakubazeubyara ifumbiyigisyocyohasipelvic diyabeteigiheutwitegestation indwarayokubyimbaumutimamugi ///
		indwarayokubyimbaumutimanyum kubyaraumwanauvukanyeubunini igicuri umuvudukomwinshiwamaraso diyabete asima epatiteiterwanavirus ///
		uburwayibwimpyiko wigezeubagwautarikubyara indwarayumutima wabawarigezeukorerwaihohoterw nibawarahohoteweniirihehoho bl bm ///
		wabawarashatseubufashaubuvug niubuhebufashacyangwaubutaba bp bq br bs wabahariimitiyokwamugangaw wabaunywaitabidoyousmoke ///
		wabaunywainzogadoyoudrink ukundagukoreshaimitiyakinyar diastolicbp  weightinkg fetalmovements varicoseveins lowerlimbedema ///
		doyouhaveanycomplaintstoday ifyeswhichonechoicefever ifyeswhichonechoicesever ifyeswhichonechoiceabnor ifyeswhichonechoicelombo ///
		ifyeswhichonechoiceepiga ifyeswhichonechoicevomit ifyeswhichonechoicereduc ifyeswhichonechoicevagin ifyeswhichonechoicedysur ///
		ifyeswhichonechoiceincre dd ifyeswhichonechoiceexces ifyeswhichonechoicelower ifyeswhichonechoiceshort ifyeswhichonechoicechest ///
		ifyeswhichonechoiceheada ifyeswhichonechoiceblurr ifyeswhichonechoicehemat ifyeswhichonechoiceother basedonrandomorfastingblood ///
		indicatewhichinterventionwas dt du urea findingschoicediabetesmelli findingschoicegestationaldi findingschoicegestationalhy ///
		findingschoicepreeclampsia findingschoicechronichtn findingschoiceprepartumcmp findingschoicerheumatichear findingschoiceother{
		 	bysort recordid (`var'): replace `var'=`var'[1]
		 }
		 
		foreach var of varlist numberofstillbirth numberofdeadchildrendc numberoflivechildrenlc numberofcsectioncs yearoflastcsection ///
		gestationalagegabasedonlm uterineheightuhincm by bz nameofdatacollector gestationalageinweeks heartrateinbeatsmin systolicbp ///
		temperatureinoc respiratoryratebreathspermi heightincm muacincm fundalheightincm bmi fetalpresentation fetalheartbeatsbeatpermin ///
		numberoffetus fastingbloodglucoseinmgdl randombloodglucosemgdl glucosuria proteuniria ifpositivehowmanycrosses serumcreatininemgdl ///
		bloodglucosemgdl hemoglobin whitebloodcellwbc rdc plateletteplt syphilistest ifotherfindingspleasespecif othercomments ///
		nameofthehealthproviderwho {
			bysort recordid (`var'): replace `var'=`var'[_N]
		}
		
		foreach var of varlist es{
			bysort recordid (`var'): replace `var' = `var'[1]
		}
		
		tabulate glucosuria,missing
		replace glucosuria = "Negative" if glucosuria=="Neg "
		replace glucosuria= "Negative" if glucosuria=="Neg"
		replace glucosuria= "Negative" if glucosuria=="0"
		replace glucosuria= "Negative" if glucosuria=="88"
		replace glucosuria= "Negative" if glucosuria=="Negative "
		replace glucosuria= "Negative" if glucosuria=="Ng"
		replace glucosuria= "Negative" if glucosuria==" Neg"
		replace glucosuria= "." if glucosuria=="Seraphine mukamuganga "
		replace glucosuria= "." if glucosuria==" "
		
		
		label define positive_negative 1 "Positive" 0 "Negative"
		
		foreach var of varlist glucosuria{
			replace `var'="0" if `var'=="Negative"
			replace `var'="1" if `var'=="Positive"
			destring `var', replace
			label value `var' positive_negative	
		}
		
		replace proteuniria = "Positive" if proteuniria =="Traces"
		replace proteuniria = "." if proteuniria ==" "
		tab proteuniria,missing
		
		foreach var of varlist proteuniria{
			replace `var'="0" if `var'=="Negative"
			replace `var'="1" if `var'=="Positive"
			destring `var', replace
			label value `var' positive_negative	
		}
		
		*Keep only the first occurrence of "Visit # 1" per recordid
		*-----------------------------------------------------------
		gen byte tag = 0
		sort recordid eventname
        by recordid (eventname), sort: replace tag = 1 if eventname == "Visit # 1" & _n == 1
        drop if eventname == "Visit # 1" & tag == 0 //(1,169 observations deleted)
		
		*drop some of unnecessary variables
		*-----------------------------------
		drop tag
		drop maritalstatus levelofeducation occupation typeofinsurance districtofresidence
		

        *correcting tping errors in the dataset and creating categorical variable for gestational age in weeks
        *-----------------------------------------------------------
		tab gestationalageinweeks,missing
		replace gestationalageinweeks = "7" if gestationalageinweeks =="7w1d"
		replace gestationalageinweeks = "7" if gestationalageinweeks =="7w2d"
		replace gestationalageinweeks = "8" if gestationalageinweeks =="8 weeks"
		replace gestationalageinweeks = "8" if gestationalageinweeks =="8w5"
	   replace gestationalageinweeks = "8" if gestationalageinweeks =="Kwizera Emmanuel "
	   	replace gestationalageinweeks = "8" if gestationalageinweeks =="Q4"
		replace gestationalageinweeks = "8" if gestationalageinweeks =="Q7"
		replace gestationalageinweeks = "8" if gestationalageinweeks =="UNKNOWN "
		destring gestationalageinweeks, replace
		replace gestationalageinweeks = . if gestationalageinweeks >42 //(14 real changes made, 14 to missing)


		
		
		recode gestationalageinweeks (min/11 = 1 "<12 weeks")(12/23 = 2 "12-23 weeks")(24/28 = 3 "24-28 weeks")(29/36 = 4 "29-36 weeks")(37/max = 5 ">=37 weeks"), generate (gestational_age_in_weeks_cat)
		label define agecat 1"<12 weeks" 2"12-23 weeks" 3"24-28 weeks" 4"29-36 weeks" 5">=37 weeks"
		label value gestational_age_in_weeks_cat agecat
		label variable gestational_age_in_weeks_cat "categories of gestational age in weeks"
		
		order gestationalageinweeks gestational_age_in_weeks_cat, before(heartrateinbeatsmin)
		
		*creating categorical variable for systolic blood pressure
		*----------------------------------------------------------
		tab systolicbp, missing
		destring systolicbp, replace
		
		recode systolicbp (min/119 = 1 "Normal")(120/max = 2 "Abnormal"), generate (systolic_bp_cat)
		label define sbp 1"Normal" 2"Abnormal" 
		label value systolic_bp_cat sbp
		label variable systolic_bp_cat "systolic blood pressure categories"
		order systolicbp systolic_bp_cat, before (diastolicbp)
		
		
				tab systolic_bp_cat, missing
				
		*creating categorical variable for diastolic blood pressure
		*----------------------------------------------------------
		tab diastolicbp, missing
		recode diastolicbp (min/79 = 1 "Normal")(80/max = 2 "Abnormal"), generate (diastolic_bp_cat)
		label define dbp 1"Normal" 2"Abnormal" 
		label value diastolic_bp_cat dbp
		label variable diastolic_bp_cat "diastolic_blood_pressure_categories"
		order diastolicbp diastolic_bp_cat, before(temperatureinoc)
		
		tab diastolic_bp_cat, missing
		
		*creating categorical variable for fasting blood glucose level
		*-------------------------------------------------------------
		tab fastingbloodglucoseinmgdl, missing
		replace fastingbloodglucoseinmgdl = "57" if fastingbloodglucoseinmgdl == "0,57"
		replace fastingbloodglucoseinmgdl = "80" if fastingbloodglucoseinmgdl == "8o"
		replace fastingbloodglucoseinmgdl = "99" if fastingbloodglucoseinmgdl == "9q"
		replace fastingbloodglucoseinmgdl = "197" if fastingbloodglucoseinmgdl == "I97"
		replace fastingbloodglucoseinmgdl = "." if fastingbloodglucoseinmgdl == "Negative"
		replace fastingbloodglucoseinmgdl = "." if fastingbloodglucoseinmgdl == "Negative "
		
		destring fastingbloodglucoseinmgdl, replace
		
		recode fastingbloodglucoseinmgdl (min/59 = 1 "<60mg/dl")(60/91 = 2 "60-91mg/dl")(92/125 = 3 "92-125mg/dl")(126/max = 4 ">=126mg/dl"), generate (fasting_blood_glucose_level_cat)
		label define fbgl 1"<60mg/dl" 2"60-91mg/dl" 3"92-125mg/dl" 4">=126mg/dl"
		label value fasting_blood_glucose_level_cat fbgl
		label variable fasting_blood_glucose_level_cat "categories of fasting blood glucose level"
		order fastingbloodglucoseinmgdl fasting_blood_glucose_level_cat,before(randombloodglucosemgdl)
		
		tab fasting_blood_glucose_level_cat , missing
		
		*creating categorical variable for syphilis test
		*------------------------------------------------
		tab syphilistest, missing 
		label define pos_neg 1 "Positive" 0 "Negative"
		
		foreach var of varlist syphilistest{
			replace `var'="0" if `var'=="negative"
			replace `var'="1" if `var'=="Positive"
			destring `var', replace
			label value `var' pos_neg	
		}
		
		codebook syphilistest
		
		*creating categorical variable for body mass index(BMI)
		*------------------------------------------------------
		/*Since bmi has big values, I decided to calculate bmi by using weight and height and i also changed some height in cm observations which was seems to be unusual like i replaced 18cm with 180cm by assuming that it is error. */
		tab heightincm
		replace heightincm = "165" if heightincm == "1,65"
		replace heightincm = "155" if heightincm == "15,5"
		replace heightincm = "160" if heightincm == "16,0"
		replace heightincm = "162" if heightincm == "16,2"
		replace heightincm = "164" if heightincm == "16,4"
		replace heightincm = "166" if heightincm == "16,6"
		replace heightincm = "180" if heightincm == "18"
		replace heightincm = "130" if heightincm == "30"
		replace heightincm = "145" if heightincm == "45"
		replace heightincm = "155" if heightincm == "55"
		replace heightincm = "157" if heightincm == "57"
		replace heightincm = "158" if heightincm == "58"
		replace heightincm = "160" if heightincm == "60"
		replace heightincm = "161" if heightincm == "61"
		replace heightincm = "162" if heightincm == "62"
		replace heightincm = "165" if heightincm == "65"
		replace heightincm = "167" if heightincm == "67"
		replace heightincm = "171" if heightincm == "71"
		replace heightincm = "172" if heightincm == "72"
		replace heightincm = "178" if heightincm == "78"
		destring heightincm, replace
		generate height_m = heightincm / 100
		label variable height_m "height in m"
		order heightincm height_m, before(muacincm)
		
		tab weightinkg, missing
		*deleting unsual weight for pregnant women
		*------------------------------------------
		replace weightinkg = . if weightinkg <10
		replace weightinkg = . if weightinkg == 671
		
        generate bmi_new = weightinkg / (height_m^2)
		label variable bmi_new "body mass index"
		order weightinkg height_m bmi_new, before(muacincm)

		*Round bmi_new to the nearest tenth (1 decimal place)
		*----------------------------------------------------
		generate bmi_rounded = round(bmi_new, 0.1)
		label variable bmi_rounded "bmi rounded values"
		order bmi_new bmi_rounded, before(muacincm)
		
		tab bmi_rounded, missing
		
		recode bmi_rounded (min/18.4 = 1 "underweight")(18.5/24.9 = 2 "normal")(25/max = 3 "overweight"), generate (bmi_cat)
		label define bm 1"underweight" 2"normal" 3"overweight" 
		label value bmi_cat bm
		order bmi_rounded bmi_cat, before(muacincm)

		tab bmi_cat,missing
		
		*creating categorical variable for number of previous pregnancy
		*---------------------------------------------------------------
		recode numberofpreviouspregnancyg (min/2 = 1 "<3")(3/6 = 2 "3-6")(7/10 = 3 "7-10")(11/max = 4 ">10"), generate (number_of_previous_pregnancy_cat)
		label define ppc 1"<3" 2"3-6" 3"7-10" 4">10"
		label value number_of_previous_pregnancy_cat ppc
		label variable number_of_previous_pregnancy_cat "number of previous pregnancy category"
		order numberofpreviouspregnancyg number_of_previous_pregnancy_cat, before(numberoflivebirthparity) 
		
		*creating categorical variable of mother's age
		*---------------------------------------------
		tab ageifbirthdateisunknow, missing
		recode ageifbirthdateisunknow (min/19 = 1 "<20")(20/30 = 2 "20-30")(31/35 = 3 "31-35")(36/40 = 4 "36-40")(41/max = 5 ">=40"), generate(age_cat)
		label define age 1"<20" 2"20-30" 3"31-35" 4"36-40" 5">=40"
		label value age_cat age
		label variable age_cat "Mother's age category"
		order ageifbirthdateisunknow age_cat, before(marital_status) 
		
		*-------------------------------------------------
		*-------------------------------------------------
		*///////////////DATA ANALYSIS/////////////////////
		*-------------------------------------------------
		*-------------------------------------------------
		
		* Total number of women who attended each visit
		*----------------------------------------------
		tab eventname, missing
		
		*Gestational Age Category Distribution Across Different Visits
		*-------------------------------------------------------------
		tab gestational_age_in_weeks_cat if eventname == "Visit # 1", missing
		tab gestational_age_in_weeks_cat if eventname == "Visit #2",missing
	    tab gestational_age_in_weeks_cat if eventname == "Visit #3",missing
		tab gestational_age_in_weeks_cat if eventname == "Visit # 4",missing
		tab gestational_age_in_weeks_cat if eventname == "Visit #5", missing
		tab gestational_age_in_weeks_cat if eventname == "Visit #6",missing
		tab gestational_age_in_weeks_cat if eventname == "Visit #7",missing
		tab gestational_age_in_weeks_cat if eventname == "Visit #8",missing
		
		*or
		*---
		tab gestational_age_in_weeks_cat eventname,missing
		
		*Systolic blood pressure levels Distribution Across Different Visits
		*-------------------------------------------------------------
		tab systolic_bp_cat eventname , missing
		
		tab systolic_bp_cat if eventname == "Visit # 1", missing
		tab systolic_bp_cat if eventname == "Visit #2",missing
	    tab systolic_bp_cat if eventname == "Visit #3",missing
		tab systolic_bp_cat if eventname == "Visit # 4",missing
		tab systolic_bp_cat if eventname == "Visit #5", missing
		tab systolic_bp_cat if eventname == "Visit #6",missing
		tab systolic_bp_cat if eventname == "Visit #7",missing
		tab systolic_bp_cat if eventname == "Visit #8",missing
		
		*Diastolic blood pressure levels Distribution Across Different Visits
		*-------------------------------------------------------------
		tab diastolic_bp_cat eventname , missing
		
		tab diastolic_bp_cat if eventname == "Visit # 1", missing
		tab diastolic_bp_cat if eventname == "Visit #2",missing
	    tab diastolic_bp_cat if eventname == "Visit #3",missing
		tab diastolic_bp_cat if eventname == "Visit # 4",missing
		tab diastolic_bp_cat if eventname == "Visit #5", missing
		tab diastolic_bp_cat if eventname == "Visit #6",missing
		tab diastolic_bp_cat if eventname == "Visit #7",missing
		tab diastolic_bp_cat if eventname == "Visit #8",missing
		
		
		*Fasting blood glucose levels Distribution Across Different Visits
		*-------------------------------------------------------------
		tab fasting_blood_glucose_level_cat eventname , missing
		
		tab fasting_blood_glucose_level_cat if eventname == "Visit # 1", missing
		tab fasting_blood_glucose_level_cat if eventname == "Visit #2",missing
	    tab fasting_blood_glucose_level_cat if eventname == "Visit #3",missing
		tab fasting_blood_glucose_level_cat if eventname == "Visit # 4",missing
		tab fasting_blood_glucose_level_cat if eventname == "Visit #5", missing
		tab fasting_blood_glucose_level_cat if eventname == "Visit #6",missing
		tab fasting_blood_glucose_level_cat if eventname == "Visit #7",missing
		tab fasting_blood_glucose_level_cat if eventname == "Visit #8",missing
		
		*association between gestational_age_in_weeks_cat and systolic_bp_cat
		*-----------------------------------------------------
		tab gestational_age_in_weeks_cat systolic_bp_cat, col chi exact
		
		*association between gestational_age_in_weeks_cat and diastolic_bp_cat
		*-----------------------------------------------------
		tab gestational_age_in_weeks_cat diastolic_bp_cat, col chi exact
		tab gestational_age_in_weeks_cat GDM_status, col chi exact
		
		*association between gestational_age_in_weeks_cat and fasting_blood_glucose_level_cat
		*-----------------------------------------------------
		tab gestational_age_in_weeks_cat fasting_blood_glucose_level_cat, col chi exact
		
		*syphilis test Distribution Across Different Visits
		*---------------------------------------------------
		
		tab syphilistest eventname, missing
		
		tab syphilistest if eventname == "Visit # 1", missing
		tab syphilistest if eventname == "Visit #2",missing
	    tab syphilistest if eventname == "Visit #3",missing
		tab syphilistest if eventname == "Visit # 4",missing
		tab syphilistest if eventname == "Visit #5", missing
		tab syphilistest if eventname == "Visit #6",missing
		tab syphilistest if eventname == "Visit #7",missing
		tab syphilistest if eventname == "Visit #8",missing
		
		*association between gestational_age_in_weeks_cat and syphilistest
		*-----------------------------------------------------
		tab gestational_age_in_weeks_cat syphilistest, col chi exact
		
		*bmi_cat Distribution Across Different Visits
		*---------------------------------------------------
		
		tab bmi_cat eventname, missing
		
		tab bmi_cat if eventname == "Visit # 1", missing
		tab bmi_cat if eventname == "Visit #2",missing
	    tab bmi_cat if eventname == "Visit #3",missing
		tab bmi_cat if eventname == "Visit # 4",missing
		tab bmi_cat if eventname == "Visit #5", missing
		tab bmi_cat if eventname == "Visit #6",missing
		tab bmi_cat if eventname == "Visit #7",missing
		tab bmi_cat if eventname == "Visit #8",missing
		
		*association between gestational_age_in_weeks_cat and systolicbp
		*---------------------------------------------------------------
		tab number_of_previous_pregnancy_cat systolic_bp_cat, col chi exact
		
		*association between gestational_age_in_weeks_cat and diastolicbp
		*-----------------------------------------------------
		tab number_of_previous_pregnancy_cat diastolic_bp_cat, col chi exact
		
		*association between gestational_age_in_weeks_cat and body mass index
		*---------------------------------------------------------------------
		tab gestational_age_in_weeks_cat bmi_cat, col chi exact
		
		*association between number of previous pregnancy and fasting blood glucose
		*--------------------------------------------------------------------------
		tab number_of_previous_pregnancy_cat fasting_blood_glucose_level_cat, col chi
		
		*association between age_cat and systolic blood pressure
		*----------------------------------------------------------------------------
		tab age_cat systolic_bp_cat, col chi
		
		*association between age_cat and diastolic blood pressure
		*----------------------------------------------------------------------------
		tab age_cat diastolic_bp_cat, col chi exact
		
		*association between age_cat and fasting blood glucose
		*-----------------------------------------------------
		tab age_cat fasting_blood_glucose_level_cat, col chi
		tab 
		
		
		
		
order eventname gestational_age_in_weeks_cat, before(repeatinstrument)					
					
keep if gestational_age_in_weeks_cat == 1
keep if gestational_age_in_weeks_cat == 2


replace numberofcsectioncs = "0" if numberofcsectioncs == "00" /*(6 real changes made)*/
replace numberofcsectioncs = "." if numberofcsectioncs == "2019" /*(1 real change made)*/
replace numberofcsectioncs = "0" if numberofcsectioncs == "O" /*(2 real changes made)*/
destring numberofcsectioncs, replace

******************************************
*-----------------------------------------
* identifying factors associated with GDM
*-----------------------------------------
*******************************************
****************************************************
*1. identifying duplicates, list them and remove them
****************************************************
duplicates report recordid
duplicates list recordid
duplicates drop recordid, force /*(1,884 observations deleted)*/

******************************************************
* 2. Create diagnosis variable based on IADPSG
******************************************************
gen diagnosis = ""

* NA: Missing fasting blood glucose
replace diagnosis = "NA" if missing(fastingbloodglucoseinmgdl)

* GDM: 24–28 weeks and 92 ≤ FBG < 126
replace diagnosis = "GDM" if diagnosis == "" & ///
    gestationalageinweeks >= 24 & gestationalageinweeks <= 28 & ///
    fastingbloodglucoseinmgdl >= 92 & fastingbloodglucoseinmgdl < 126

* Overt Diabetes: >24 weeks and FBG ≥ 126
replace diagnosis = "Overt Diabetes" if diagnosis == "" & ///
    gestationalageinweeks > 24 & fastingbloodglucoseinmgdl >= 126
	
* Non-GDM: All remaining participants with valid FBG
replace diagnosis = "Non-GDM" if diagnosis == ""

******************************************************
* 3. Check results
******************************************************
tab diagnosis

******************************************************
* 3. Encode diagnosis to numeric
******************************************************
encode diagnosis, gen(GDM_status)
label list GDM_status

*****************************************************
* 4. Keep only GDM and Non-GDM for analysis
******************************************************
keep if GDM_status == 1 | GDM_status == 3 /*(163 observations deleted)*/

******************************************************
* 5. Check results
******************************************************
tab GDM_status
summarize fastingbloodglucoseinmgdl

******************************************************
* 4. Explore potential risk factors
******************************************************
tab age_cat GDM_status ,col chi exact
tab bmi_cat GDM_status , col chi exact
*tab diastolic_bp_cat GDM_status, col chi exact
hist diastolicbp, norm
hist systolicbp, norm
hist bmi_rounded, norm
hist ageifbirthdateisunknow, norm
ttest ageifbirthdateisunknow, by(GDM_status)
ranksum ageifbirthdateisunknow, by(GDM_status)
ttest bmi_rounded, by(GDM_status)
ttest systolicbp, by(GDM_status)
ttest diastolicbp, by(GDM_status)
tab number_of_previous_pregnancy_cat GDM_status , col chi exact
histogram numberoflivebirthparity, normal
ranksum numberoflivebirthparity, by(GDM_status)



******************************************************
* 5. Logistic regression - univariate
******************************************************
logistic GDM_status i.age_cat
logistic GDM_status i.bmi_cat
logistic GDM_status i.number_of_previous_pregnancy_cat
logistic GDM_status i.marital_status
logistic GDM_status i.education_level

******************************************************
* 6. Logistic regression - multivariable
******************************************************
logistic GDM_status i.age_cat i.bmi_cat i.number_of_previous_pregnancy_cat ///
        i.marital_status i.education_level i.occupation_cat

******************************************************
* 7. Display Odds Ratios
******************************************************
logistic GDM_status i.age_cat i.bmi_cat i.number_of_previous_pregnancy_cat ///
        i.marital_status i.education_level i.occupation_cat, or

******************************************************
* 8. Model diagnostics
******************************************************
estat gof
estat ic


export delimited "GDM_data.csv", replace


tab systolic_bp_cat GDM_status, col chi exact
tab diastolic_bp_cat GDM_status, col chi exact
tab gestational_age_in_weeks_cat GDM_status, col chi exact
ranksum gestationalageinweeks, by(GDM_status)
ttest diastolicbp, by(GDM_status)
tab marital_status GDM_status, col chi exact
tab education_level GDM_status, col chi exact
tab occupation_cat GDM_status, col chi exact
tab insurance_type GDM_status, col chi exact
tab home_district GDM_status, col chi exact
hist numberofpreviouspregnancyg, norm
ranksum numberofpreviouspregnancyg, by(GDM_status)
hist numberoflivebirthparity, norm
ranksum numberoflivebirthparity, by(GDM_status)
hist numberofmiscarriage, norm
ranksum numberofmiscarriage, by(GDM_status)
tab umuvudukowamarasohypetension GDM_status, col chi exact
hist weightinkg, norm
ttest weightinkg, by(GDM_status)

tabulate ageifbirthdateisunknow
replace ageifbirthdateisunknow = . if ageifbirthdateisunknow <12 /*(24 real changes made, 24 to missing)*/
summarize ageifbirthdateisunknow, detail
hist ageifbirthdateisunknow, norm
ranksum ageifbirthdateisunknow, by(GDM_status)

hist bmi_rounded, norm
ttest bmi_rounded, by(GDM_status)
summarize bmi_rounded, detail

tab glucosuria GDM_status, col chi exact 
tab bmi_cat GDM_status, col chi exact
tab fasting_blood_glucose_level_cat GDM_status, col chi exact
tab asima GDM_status, col chi exact
tab syphilistest GDM_status, col chi exact
tab diyabeteigiheutwitegestation GDM_status, col chi exact
tab umuvudukowamarasohypetension GDM_status, col chi exact
tab diyabete GDM_status, col chi exact
tab wabahariimitiyokwamugangaw GDM_status, col chi exact
tab ukundagukoreshaimitiyakinyar GDM_status, col chi exact
tab findingschoicegestationalhy GDM_status, col chi exact
tab wabaunywainzogadoyoudrink GDM_status, col chi exact
tab proteuniria GDM_status, col chi exact


hist bmi_rounded,norm
ttest bmi_rounded, by(GDM_status)




