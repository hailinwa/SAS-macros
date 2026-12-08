%macro revrs(string);
  %local nstring;
  %do i = %length(&string) %to 1 %by -1;
    %let nstring = &nstring%qsubstr(&string, &i, 1);
  %end;
  &nstring
%mend;
%macro rename(varlst =, ext = 2);
  %let pointer = 1;
  %do %until(%superq(varmem) eq %str());
    %let varmem = %qsysfunc(scan(&varlst, &pointer));
    %if %superq(varmem) ne %str() %then %do;
      %unquote(&varmem&ext) = %unquote(&varmem);
      keep %unquote(&varmem&ext);
    %end;
    %let pointer = %eval(&pointer + 1);
  %end;
%mend;

%let varmem = ;
%put Reversed: %revrs(Jenner);
data demo;
  input a b c;
  datalines;
1 2 3
4 5 6
;
run;
data demo2;
  set demo;
  %rename(varlst = a b c, ext = 2);
run;
proc print data=demo2; run;
