proc Standard data=traindia1 MEAN=0 STD=1 OUT=traindata1;
VAR carat depth table x y z ;
run;

proc univariate data= outdata_z;
var price;
run;

data price_cat;

set outdata_z;
if price <= 926  then category= 'cheaper';
if price >=927 and price <=2262  then category= 'affordable';
if price >=2263 and price <=4900  then category= 'expensive';
if price >=4900 and price <=18823  then category= 'mostexpensive';

run;
