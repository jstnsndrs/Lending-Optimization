proc sort data=CD4330.perf out=testperf;
by Matchkey delqid;
run;
proc sort data=CD4330.cpr out=testcpr;
by Matchkey;
run;

*Won't merge correctly;
Data badtest;
merge testcpr testperf;
run;
Proc print data = badtest (obs = 100);
var matchkey delqid trades age;
run;

*Let's try a different approach!;
proc sql;
create table test1 as
select matchkey,count(distinct delqid) as COUNT 
from badtest 
group by matchkey having count>1;
quit;
Proc print data = test1 (obs=20);
run;


*Must be sorted before merging;
data merged;
merge testcpr testperf;
by Matchkey;
	if last.Matchkey;
	if delqid ne .; *create new dataset without missing delqid values;
	if age ne .; 
run;
*Final dataset has 1255429 observations;
proc print data=merged (obs=20);
run;
proc contents data=merged;
run;
