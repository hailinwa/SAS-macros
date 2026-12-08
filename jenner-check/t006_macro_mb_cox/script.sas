%macro mb(
  indata = ,
  event = dead,
  intv = intxsurv,
  covlst = ,
  tdvlst = ,
  selection = stepwise,
  slentry = 0.05,
  slstay = 0.05,
  detailed = 0
  );

  %if %sysfunc(prxmatch(%str(/\|\|/), &covlst)) %then %do;
    %let catlst = %sysfunc(prxchange(%str(s/^(.*) \|\| (.*)$/$1/), 1, &covlst));
    %let catlst = %sysfunc(prxchange(%str(s/(\w+)\|(\w+)/$1 $2/), -1, &catlst));
    %let covlst = %sysfunc(prxchange(%str(s/^(.*) \|\| (.*)$/$1 $2/), 1, &covlst));
  %end;
  %else %do;
    %let catlst = &covlst;
    %let catlst = %sysfunc(prxchange(%str(s/(\w+)\|(\w+)/$1 $2/), -1, &catlst));
  %end;

  data _mb_init_;
    set &indata;
    where not missing(&event) and not missing(&intv);
  run;

  %if &tdvlst ~= %then %do;
    %let ntdvlst = %sysfunc(countw(&tdvlst));
    %do i = 1 %to &ntdvlst;
      %let tdv = %scan(&tdvlst, &i, %str( ));
      proc sql noprint;
        select count(distinct &tdv)
        into :tdvcatcnt&i trimmed from _mb_init_;
        select mean(&tdv) as value
        into :tdv&i.value1 - :tdv&i.value&&tdvcatcnt&i from _mb_init_
        group by &tdv order by value;
        select min(&tdv)
        into :tdv&i.ref trimmed from _mb_init_;
      quit;
    %end;
  %end;

  ods listing select %if &detailed %then ALL; %else ModelBuildingSummary;;
  proc phreg data = _mb_init_;
    class &catlst;
    model &intv * &event(0) = &covlst
    %if &tdvlst ~= %then %do;
      %let ntdvlst = %sysfunc(countw(&tdvlst));
      %do i = 1 %to &ntdvlst;
        %let tdv = %scan(&tdvlst, &i, %str( ));
        %do j = 2 %to &&tdvcatcnt&i;
          t&j._&tdv
        %end;
      %end;
    %end;
    / risklimits selection = &selection slentry = &slentry slstay = &slstay;
    %if &tdvlst ~= %then %do;
      %let ntdvlst = %sysfunc(countw(&tdvlst));
      %do i = 1 %to &ntdvlst;
        %let tdv = %scan(&tdvlst, &i, %str( ));
        %do j = 2 %to &&tdvcatcnt&i;
          t&j._&tdv = log(&intv) * (&tdv = &&tdv&i.value&j);
        %end;
      %end;
    %end;
  run;
  quit;
  ods listing select ALL;
%mend;

data cohort;
  call streaminit(11);
  do i = 1 to 90;
    age = 1 + mod(i, 3);
    sex = 1 + mod(i, 2);
    kps = 1 + mod(i*7, 2);
    dead = (rand('uniform') < 0.55 + 0.1*(age=3));
    intxsurv = round(rand('exponential') * 12 * (1 + 0.4*(age=1)), 0.1) + 0.1;
    output;
  end;
  drop i;
run;
%mb(indata=cohort, event=dead, intv=intxsurv, covlst=age sex kps, selection=stepwise, detailed=1);
