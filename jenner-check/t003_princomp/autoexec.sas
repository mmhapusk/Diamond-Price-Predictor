options obs=100; /* cap input rows for the captured run */

/* sample rows standing in for the author's G:\ diamonds data */
data traindia1;
  length cut $12 color $1 clarity $4;
  input VAR1 carat cut color clarity depth table price x y z;
  datalines;
1 1.56 Good E IF 58.5 60.5 8383 9.48 9.45 5.69
2 0.64 Ideal F SI1 58.7 54.1 2853 5.78 5.76 3.47
3 1.07 Premium G SI2 59.7 60.1 5154 7.57 7.58 4.54
4 1.69 Very_Good H VS1 58.7 54.7 9021 9.97 9.95 5.98
5 0.63 Fair I VS2 59.2 60.9 2994 5.81 5.77 3.49
6 0.57 Good J VVS1 60.6 57.2 2441 5.49 5.46 3.29
7 1.79 Ideal D VVS2 62.9 56.0 10040 10.51 10.49 6.31
8 0.75 Premium E I1 61.6 59.9 3015 6.32 6.34 3.79
9 0.52 Very_Good F IF 58.7 56.9 1880 5.31 5.30 3.19
10 0.92 Fair G SI1 61.1 56.3 4453 6.98 7.02 4.19
11 1.14 Good H SI2 63.4 59.8 5732 7.84 7.85 4.70
12 1.02 Ideal I VS1 62.5 54.7 4897 7.32 7.34 4.39
13 1.74 Premium J VS2 59.5 55.1 9165 10.23 10.24 6.14
14 1.02 Very_Good D VVS1 62.1 59.5 5151 7.40 7.40 4.44
15 0.57 Fair E VVS2 58.7 54.1 2718 5.52 5.49 3.31
16 1.73 Good F I1 59.8 60.4 9400 10.25 10.25 6.15
17 1.06 Ideal G IF 63.8 56.6 5225 7.54 7.51 4.53
18 1.31 Premium H SI1 62.2 57.7 6755 8.62 8.66 5.17
19 0.33 Very_Good I SI2 62.8 61.2 1103 4.54 4.49 2.72
20 1.33 Fair J VS1 60.0 56.5 7031 8.54 8.51 5.12
21 1.66 Good D VS2 63.4 54.1 9137 9.97 9.96 5.98
22 0.98 Ideal E VVS1 63.5 57.7 5090 7.30 7.30 4.38
23 1.70 Premium F VVS2 61.2 56.3 9369 10.14 10.10 6.08
24 1.24 Very_Good G I1 63.4 59.6 5960 8.24 8.26 4.94
25 0.88 Fair H IF 63.5 54.7 4108 6.80 6.83 4.08
26 1.31 Good I SI1 59.2 59.1 6897 8.52 8.56 5.11
27 1.14 Ideal J SI2 62.3 61.5 5859 7.85 7.85 4.71
28 0.58 Premium D VS1 59.0 61.4 2667 5.56 5.57 3.34
29 0.49 Very_Good E VS2 58.4 56.3 2097 5.33 5.37 3.20
30 0.81 Fair F VVS1 60.2 56.0 4197 6.49 6.52 3.89
31 1.60 Good G VVS2 59.4 60.8 8584 9.60 9.56 5.76
32 0.62 Ideal H I1 61.4 54.9 2625 5.85 5.84 3.51
33 0.86 Premium I IF 60.3 57.3 3955 6.68 6.64 4.01
34 0.62 Very_Good J SI1 62.5 57.7 2552 5.67 5.67 3.40
35 0.99 Fair D SI2 59.3 61.8 4761 7.18 7.21 4.31
36 1.07 Good E VS1 61.0 61.1 5469 7.66 7.70 4.60
37 0.36 Ideal F VS2 62.8 61.7 1315 4.83 4.87 2.90
38 1.74 Premium G VVS1 60.9 61.4 9403 10.36 10.34 6.21
39 1.57 Very_Good H VVS2 60.7 59.0 8796 9.59 9.63 5.75
40 1.75 Fair I I1 60.1 56.6 8995 10.28 10.30 6.17
41 0.38 Good J IF 62.9 58.5 1168 4.93 4.97 2.96
42 0.40 Ideal D SI1 61.7 56.9 1546 4.91 4.87 2.95
43 1.55 Premium E SI2 59.2 59.4 8542 9.48 9.45 5.69
44 1.20 Very_Good F VS1 58.8 56.0 6228 7.98 8.01 4.79
45 1.51 Fair G VS2 58.1 61.0 8108 9.27 9.29 5.56
46 1.01 Good H VVS1 58.9 55.4 5429 7.42 7.46 4.45
47 0.80 Ideal I VVS2 62.1 59.1 4134 6.50 6.50 3.90
48 1.69 Premium J I1 58.7 61.4 8454 10.07 10.04 6.04
49 1.01 Very_Good D IF 60.0 55.5 4947 7.24 7.23 4.34
50 0.34 Fair E SI1 59.1 54.7 1021 4.72 4.76 2.83
51 1.62 Good F SI2 59.2 54.6 8991 9.87 9.85 5.92
52 1.64 Ideal G VS1 62.5 60.0 9045 9.80 9.81 5.88
53 1.45 Premium H VS2 59.1 60.5 8016 9.09 9.12 5.45
54 0.48 Very_Good I VVS1 63.4 54.5 1961 5.24 5.22 3.14
55 0.86 Fair J VVS2 61.7 61.5 4584 6.64 6.60 3.99
56 1.57 Good D I1 58.5 58.5 8492 9.65 9.70 5.79
57 1.59 Ideal E IF 63.6 59.5 8725 9.69 9.72 5.82
58 1.01 Premium F SI1 58.9 60.4 5221 7.36 7.32 4.42
59 1.50 Very_Good G SI2 61.7 61.6 7659 9.27 9.31 5.56
60 1.09 Fair H VS1 63.1 60.3 5464 7.55 7.57 4.53
;
run;

data traindia; set traindia1; run;

data traindia; set traindia;
cut_Fair=(cut='Fair'); cut_Good=(cut='Good'); cut_Ideal=(cut='Ideal'); cut_Premium=(cut='Premium');
color_D=(color='D'); color_E=(color='E'); color_F=(color='F'); color_G=(color='G'); color_H=(color='H'); color_I=(color='I');
clarity_I1=(clarity='I1'); clarity_IF=(clarity='IF'); clarity_SI1=(clarity='SI1'); clarity_SI2=(clarity='SI2'); clarity_VS1=(clarity='VS1'); clarity_VS2=(clarity='VS2'); clarity_VVS1=(clarity='VVS1');
run;
/* stand-in for the author's saved outdata_z */
proc standard data=traindia mean=0 std=1 out=outdata_z; var carat depth table x y z; run;
