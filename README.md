R version 4.3.1 (2023-06-16 ucrt)

# Biodiv_Experiment R scripts:

1. Packages
  (only the first time, to install all necessary packages)


###----- These PREPERATION scripts have to be run in this exact order! -----###

2.1 Weight_perDay
  (Calculates wet weight/ buoyant weight for each day of experiment which is needed) 
  
2.2 AFDW_perDay
  (Calculates AFDW from the wet weight) 
  
2.3 Preparation_Data
  (Outlier detection in O2 measurements and calculation as well as normalization of photosynthesis & respiration; Fist quality check) 
  
2.4 Preparation_TA
  (Total Alkalinity calculation and Typing error correction) 
  
2.5 Preparation_Calcification
  (Calcification calculation and outlier detection/ quality check)
  
2.6 Preparation_ExpectedValue
  (Combine O2 and Calc data; Calculate expected values, based on single fragments for O2 data and calcification data)
  
2.7 Preparation PAM
  
  
###----- These ANALYSIS scripts can be run in a different order -----###
  
3.1 Analysis_measuredValues
  (Graphs and statistical analysis with all measured values)
  
3.2 Analysis_DominanceDif
  (Expected vs Observed graphs of stony coral, soft coral and macroalgae biomass dominance incubations)
  
3.3 MacSoft_Triple  
(Expected vs Observed graphs of stony coral, soft coral and macroalgae mixed incubations)

3.4 Summary heatmap of analysis 3.2 and 3.3
  
3.5 Analysis_PAM
