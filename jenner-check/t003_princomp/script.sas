proc princomp data=outdata_z out=outdata_pca ;
VAR price  carat depth table x y z cut_Fair cut_Ideal cut_Premium cut_Good color_D color_E color_F color_G color_H color_I clarity_I1 clarity_IF clarity_SI1 clarity_SI2 clarity_VS1 clarity_VS2
clarity_VVS1;
run;
