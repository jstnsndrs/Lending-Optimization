Data merged1;
set class.merged;
if delqid <3 then goodbad = 0;
else goodbad =1;
run;

Proc freq data = merged1;
tables goodbad;
run;


* Drop variables;
data creditrisk;
  set merged1;
  drop age beacon cashamt cashbal chgoffid cycledt 
  	latefee numcash numpay numpur opendate
	ovlimfee payamt paydue puramt purbal tbal;
run;
