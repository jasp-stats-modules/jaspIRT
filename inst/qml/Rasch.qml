// RaschAnalysis.qml
// GUI for Rasch module (JASP-style). Controls map to options used in the R file.
// Comments explain each control.

import QtQuick
import QtQuick.Layouts
import JASP.Controls
import JASP.Widgets
import JASP

Form
{
  id: form
  info: qsTr("Rasch analysis: fit IRT (mirt), compute fit statistics, plots, reliability and DIF.")


  // --- Variable selection: items (multiple) + factors -------------------------------

	VariablesForm
	{
		preferredHeight: 400 * preferencesModel.uiScale
		AvailableVariablesList			{ name: "allVariablesList" }
		AssignedVariablesList			{ name: "var_dichotom";	title: qsTr("Dichtomous Items");	info: qsTr("When the subjects have been assigned into two or more separate groups this variable can be selected.")	; allowedColumns: ["nominal","ordinal"]}
		}

  Section
  {
    title: qsTr("Models")
    columns: 1

    Group{
    columns: 1

      title: qsTr("IRT Models")

      CheckBox { name: "userasch";       label: qsTr("Rasch-Model (free estimated variance)") ; checked: true }
      CheckBox { name: "use1pl";       label: qsTr("1PL-Model (no estimation of variance)") ; checked: false }
      CheckBox { name: "use2pl";       label: qsTr("2PL-Model") ; checked: false }
      CheckBox { name: "use3pl";       label: qsTr("3PL-Model (lower asymptote only)") ; checked: false }
      CheckBox { name: "use3plu";       label: qsTr("3PLu-Model (upper asymptote only)") ; checked: false }
      CheckBox { name: "use4pl";       label: qsTr("4PL-Model") ; checked: false }
      CheckBox { name: "use5pl";       label: qsTr("5PL-Model (estimate asymmetric logistic response curves)") ; checked: false }

            DropDown{
            name: "method"
            label: qsTr("Estimation algorithm")
            values: [{label: "EM", value: "EM", info: qsTr("standard EM algorithm with fixed quadrature")},
            {label: "QMCEM", value: "QMCEM", info: qsTr("uasi-Monte Carlo EM estimation")},
            {label: "MCEM", value: "MCEM", info: qsTr("Monte Carlo EM estimation")},
            {label: "MHRM", value: "MHRM", info: qsTr("MH-RM algorithm")},
            {label: "SEM", value: "SEM", info: qsTr("Stochastic EM algorithm (first two stages of the MH-RM stage using an optimizer other than a single Newton-Raphson iteration")},
            {label: "BL", value: "BL", info: qsTr("Bock and Lieberman approach (generally not recommended for longer tests)")}]
      }


    }

  }

  Section
  {
    title: qsTr("Model Comparison Tests")
    columns: 1

    Group{
    columns: 2
			title:	qsTr("Fit statistics")

      CheckBox { name: "fit_loglik";       label: qsTr("LogLik") }
      CheckBox { name: "fit_AIC";       label: qsTr("AIC") }
      CheckBox { name: "fit_BIC";       label: qsTr("BIC") }
      CheckBox { name: "fit_SABIC";       label: qsTr("sample size adjusted BIC") }
      CheckBox { name: "fit_M2";       label: qsTr("M2 - statistics") }
      CheckBox { name: "fit_CFI";       label: qsTr("CFI fit statistics") }
      CheckBox { name: "fit_TLI";       label: qsTr("TLI fit statistics") }
    }


  }

  // --- Micro Level ---------------------------
  Section
  {
    title: qsTr("Micro Level (Polarity, Monotonocity, Frequency)")
    columns: 2

    CheckBox { name: "showfrequency";       label: qsTr("Show Frequencies") ; checked: false }
    CheckBox { name: "showpolarity";       label: qsTr("Show Polarity & direction") ; checked: false }
    // CheckBox { name: "showandrichthresholds";       label: qsTr("Show Andrich thresholds") ; checked: false }
  }


  // --- Meso Level ---------------------------
  Section
  {
    title: qsTr("Meso Level (Measures, Fit)")
    columns: 2

    Group{
    columns: 1
			title:	qsTr("Person Measures")


            DropDown{
              name: "engine"
              label: qsTr("Estimation method")
              values: [{label: "EAP", value: "EAP", info: qsTr("expected a-posteriori")},
              {label: "MAP", value: "MAP", info: qsTr("maximum a-posteriori (i.e, Bayes modal)")},
              {label: "ML", value: "ML", info: qsTr("maximum likelihood")},
              {label: "WLE", value: "WLE", info: qsTr("weighted maximum-likelihood ")},
              {label: "EAPsum", value: "EAPsum", info: qsTr("expected a-posteriori for each sum score")},
              {label: "plausible", value: "plausible", info: qsTr("a single plausible value imputation for each case")}]
      }

      CheckBox { name: "Personmeasure_central";		label: qsTr("Central Tendencies");			info: qsTr("Central Tendencies of the Personmeasure distribution")}
			CheckBox { name: "Personmeasure_dispersion";		label: qsTr("Dispersion");			info: qsTr("Dispersions of the Personmeasure distribution") }
			CheckBox { name: "Personmeasure_quant";		label: qsTr("Quartiles");			info: qsTr("Quartiles of the Personmeasure distribution") }

    }



		Group{
			title:	qsTr("Item Difficulties")
			CheckBox { name: "Itemdiff_central";		label: qsTr("Central Tendencies");			info: qsTr("Central Tendencies of the Item Difficulties") }
			CheckBox { name: "Itemdiff_dispersion";		label: qsTr("Dispersion");			info: qsTr("Dispersions of the Item Difficulties") }
			CheckBox { name: "Itemdiff_quant";		label: qsTr("Quartiles");			info: qsTr("Quartiles of the Item Difficulties") }
		}

		Group{
		  title: qsTr("Discrimination parameter")
		  CheckBox { name: "discrim_central";		label: qsTr("Central Tendencies");			info: qsTr("Central Tendencies of the Personmeasure distribution")}
			CheckBox { name: "discrim_dispersion";		label: qsTr("Dispersion");			info: qsTr("Dispersions of the Personmeasure distribution") }
			CheckBox { name: "discrim_quant";		label: qsTr("Quartiles");			info: qsTr("Quartiles of the Personmeasure distribution") }
		}

		Group{
		  title: qsTr("Guessing parameter")
		  CheckBox { name: "guess_central";		label: qsTr("Central Tendencies");			info: qsTr("Central Tendencies of the Personmeasure distribution")}
			CheckBox { name: "guess_dispersion";		label: qsTr("Dispersion");			info: qsTr("Dispersions of the Personmeasure distribution") }
			CheckBox { name: "guess_quant";		label: qsTr("Quartiles");			info: qsTr("Quartiles of the Personmeasure distribution") }
		}


		Group{
    columns: 1
			title:	qsTr("Item Fit")
			CheckBox { name: "infit";		label: qsTr("Infit");			info: qsTr("Mean of the Personmeasure distribution") }
			CheckBox { name: "outfit";		label: qsTr("Outfit");			info: qsTr("Mean of the Personmeasure distribution") }
			CheckBox { name: "infitz";		label: qsTr("z-value of Infit");			info: qsTr("Mean of the Personmeasure distribution") }
			CheckBox { name: "outfitz";		label: qsTr("z-value of Outfit");			info: qsTr("Mean of the Personmeasure distribution") }
			     }


		Group{
		  CheckBox { name: "showitemtestcorr";       label: qsTr("Item-test correlation") ; checked: false }
		}

  }


// --- WM und Fit ---------------------------------------------------------
  Section
  {
    title: qsTr("WrightMap and Fit Plots")
    columns: 2


     RadioButtonGroup {
    name: "WrightMapRBG"
    CheckBox { name: "showWrightMap";       label: qsTr("Wright Map") ; checked: true
    CheckBox { name: "itemhist";       label: qsTr("Item Difficulties as Histogram") ; checked: false}
    CheckBox { name: "WM_flip";       label: qsTr("Flip Wright Map") ; checked: false}}
  }

  RadioButtonGroup {
    name: "itemfitplots"
    CheckBox { name: "showitemfitplot";       label: qsTr("Show Item fit plot") ; checked: false

      RadioButtonGroup {
                  name: "fitRange";
                  RadioButton { value: "strict"; label: qsTr("Strict (0.8 – 1.2)") }
                  RadioButton { value: "medium"; label: qsTr("Medium (0.7 – 1.3)"); checked: true }
                  RadioButton { value: "lenient"; label: qsTr("Lenient (0.6 – 1.4)") }
                  RadioButton { value: "veryLenient"; label: qsTr("Very lenient (0.5 – 1.7)") }
                  RadioButton { value: "exploratory"; label: qsTr("Exploratory (0.4 – 1.6)") }
              }

    CheckBox { name: "itemfitflag";       label: qsTr("Flag misfitted items") ; checked: false }}
    CheckBox { name: "showInfitOutfitScatter";label: qsTr("Show Infit-Outfit-Scatterplot");	info: qsTr("Plot Infit vs. Outfit") }

    }


    }


  // --- Information and Uncertainty Plots ---------------------------------------------------------
  Section
  {
    title: qsTr("Information and Uncertainty Plots")
    columns: 2


    RadioButtonGroup {
    name: "Item Information and probability curves"

    CheckBox { name: "showprobcurve";         label: qsTr("Show Item Probability curves") ; checked: false }
    CheckBox { name: "showICCs";               label: qsTr("Show Item Information Curves") ; checked: false
      CheckBox { name: "showICCs_SE";               label: qsTr("Include SE Curve") ; checked: false}
        DoubleField
        	{
        		info: qsTr("This is the scaling factor for the SE-Curves")

        		name: "ICC_SE_scale_factor"              // This will map to options$my_number in R
        		label: qsTr("SE scaling factor")   // qsTr allows for future translations

        		// We can add some extra control parameters
        		min: 0.0001
        		defaultValue: 1
        		fieldWidth: 50
        		max: 1000
        	}
    }
    CheckBox { name: "showstackedICCTCC";     label: qsTr("Show Item and Test information Curves") ; checked: false
    CheckBox { name: "showstackedICCTCC_SE";               label: qsTr("Include SE Curve") ; checked: false
      }
      DoubleField
        	{
        		info: qsTr("This is the scaling factor for the SE-Curves")

        		name: "TCC_SE_scale_factor"              // This will map to options$my_number in R
        		label: qsTr("SE scaling factor")   // qsTr allows for future translations

        		// We can add some extra control parameters
        		min: 0.0000001
        		defaultValue: 1
        		fieldWidth: 50
        		max: 1000
        	}
    }
  }


  VariablesForm
	{
	// Here, a .source argment must be added so that only items vom var_dich can be used as available variables!
		preferredHeight: 200 * preferencesModel.uiScale
		AvailableVariablesList			{ name: "allVariablesList_icc" }
		AssignedVariablesList			{ name: "var_icc";	title: qsTr("Items for ICC plots");	info: qsTr("Items displayed in the ICC plot")	; allowedColumns: ["nominal","ordinal"]}
		}


  }


Section {
            title: qsTr("Analysis of Differential Item Functioning (DIF)")

            columns: 2


              VariablesForm
	{

		preferredHeight: 200 * preferencesModel.uiScale
		AvailableVariablesList			{ name: "allVariablesList_dif" }
		AssignedVariablesList			{ name: "var_dif";	title: qsTr("Group value for DIF analysis (0 - reference group/1-focus group)");	info: qsTr("DIF grouping variable")	; allowedColumns: ["nominal"]; singleVariable: true}
		}



          RadioButtonGroup {
              name: "DIFmethods";
              title: qsTr("DIF method");
            CheckBox { name: "dif_mh"; label: qsTr("Mantel-Haenszel"); checked: false }
            //CheckBox { name: "dif_tid"; label: qsTr("TID"); checked: false }
            CheckBox { name: "dif_std"; label: qsTr("Standardization"); checked: false }
            CheckBox { name: "dif_logistic"; label: qsTr("Logistic regression"); checked: false }
            CheckBox { name: "dif_sibtest"; label: qsTr("SIBTEST (non-uniform DIF-detection"); checked: false }
            CheckBox { name: "dif_bd"; label: qsTr("Breslow-Day"); checked: false }
            CheckBox { name: "dif_lord"; label: qsTr("Lord"); checked: false }
            CheckBox { name: "dif_raju"; label: qsTr("Raju"); checked: false }
            CheckBox { name: "dif_IRTSimple"; label: qsTr("Simple IRT-based comparison"); checked: false }

          }



          RadioButtonGroup {
              name: "DIFplotshow"
              title: qsTr("DIF plot based on IRT (only complete cases)");
            CheckBox { name: "DIF_plot";
            label: qsTr("IRT-DIF plot");
            info: qsTr("Plot the item difficulties for both groups against each other with confidence intervals");
            checked: false

              DropDown{
                name: "DIF_plot_CI"
                label: qsTr("Confidence Interval size")
                values: [{label: "95 %", value: "1.96", info: qsTr("95 % CI")},
                {label: "99 %", value: "2.58", info: qsTr("99 % CI")},
                {label: "90 %", value: "1.645", info: qsTr("90 % CI")}]
                }

            }

            CheckBox { name: "DIF_plots_add";
            label: qsTr("Additional IRT-DIF plot(s)");
            info: qsTr("Plot theother paramters (e.g. discrimination, guessing) for both groups against each other");
            checked: false}
          }




        }


}
