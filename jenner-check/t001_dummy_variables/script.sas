data traindia; set traindia; /* creating dummy variables for cut*/
if cut = 'Fair' then cut_Fair=1;else cut_Fair=0;
if cut = 'Good'  then  cut_Good=1;else cut_Good=0;
if cut = 'Ideal' then  cut_Ideal=1;else cut_Ideal=0;
if cut = 'Premium' then cut_Premium=1;else cut_Premium=0;
run;

data traindia; set traindia; /* creating dummy variables for color*/
if color = 'D' then  color_D=1; else color_D=0; 
if color = 'E' then  color_E=1; else color_E=0; 
if color = 'F' then  color_F=1; else color_F=0; 
if color = 'G' then  color_G=1; else color_G=0; 
if color = 'H' then  color_H=1; else color_H=0; 
if color = 'I' then  color_I=1; else color_I=0; 
run;
data traindia; set traindia; /* creating dummy variables for clarity*/
if clarity = 'I1'   then  clarity_I1=1; else clarity_I1=0; 
if clarity = 'IF'   then  clarity_IF=1; else clarity_IF=0;  
if clarity = 'SI1'  then  clarity_SI1=1; else clarity_SI1=0; 
if clarity = 'SI2'  then  clarity_SI2=1; else clarity_SI2=0; 
if clarity = 'VS1'  then  clarity_VS1=1; else clarity_VS1=0; 
if clarity = 'VS2'  then  clarity_VS2=1; else clarity_VS2=0; 
if clarity = 'VVS1' then  clarity_VVS1=1; else clarity_VVS1=0; 
run;

DATA traindia2; /* dropping the variables */
set traindia (drop = VAR1 clarity cut color  );
run;
proc contents data=traindia2;
run;
