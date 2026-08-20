DATA nwf;
 INPUT @1 Acctno $13. @ 15 Actdt MMDDYY10. @ 26 Deactdt MMDDYY10. @41 DeactReason $4. @53 GoodCredit 1. @62 RatePlan 1. @65 DealerType $2. @74 Age 2. @ 80 Province $2. Sales DOLLAR10.2 ;
 FORMAT Actdt Deactdt MMDDYY10. SALES DOLLAR10.2;
DATALINES;
AC00000TEL    01/01/1999                            1        1  DC       35    QC 283.39
AC00001TEL    01/02/1999 02/02/2000     VOLU        1        3  DB       20    ON 130.56
AC00002TEL    01/03/1999 03/03/2000     INVO        1        3  DA       63    NS 515.03
AC00003TEL    01/04/1999                            2        3  DB       69    ON 915.39
AC00004TEL    01/05/1999 05/05/2000     INVO        2        2  DB       27    QC 1149.51
AC00005TEL    01/06/1999 06/06/2000     NPAY        1        1  DB       24    BC 1020.04
AC00006TEL    01/07/1999                            2        1  DC       47    NS 167.29
AC00007TEL    01/08/1999 08/08/2000     UPGR        1        3  DB       71    NS 1064.83
AC00008TEL    01/09/1999 09/09/2000     NPAY        1        3  DA       20    QC 932.22
AC00009TEL    01/10/1999                            1        1  DA       42    BC 555.02
AC00010TEL    01/11/1999 02/11/2000     NPAY        1        2  DB       31    BC 848.15
AC00011TEL    01/12/1999 03/12/2000     VOLU        1        3  DC       33    QC 565.47
AC00012TEL    01/13/1999                            2        3  DC       53    QC 827.84
AC00013TEL    01/14/1999 05/14/2000     VOLU        1        1  DB       43    BC 98.10
AC00014TEL    01/15/1999 06/15/2000     NPAY        1        3  DB       43    AB 188.59
AC00015TEL    01/16/1999                            1        1  DC       53    NS 330.04
AC00016TEL    01/17/1999 08/17/2000     UPGR        2        2  DA       26    NS 602.35
AC00017TEL    01/18/1999 09/18/2000     VOLU        1        1  DC       28    AB 723.76
AC00018TEL    01/19/1999                            2        2  DC       47    NS 316.67
AC00019TEL    01/20/1999 02/20/2000     VOLU        1        3  DC       66    BC 926.95
AC00020TEL    01/21/1999 03/21/2000     NPAY        1        2  DB       28    AB 23.83
AC00021TEL    01/22/1999                            2        3  DA       50    ON 1047.21
AC00022TEL    01/23/1999 05/23/2000     NPAY        1        1  DB       66    QC 656.47
AC00023TEL    01/24/1999 06/24/2000     VOLU        2        2  DA       25    BC 1056.89
;
RUN;

Data Status_ActDeact;
    set nwf;
    if not missing(Deactdt) then Status = 'Deactivated';
    else if not missing(Actdt) and missing(Deactdt) then Status = 'Activated';
    else Status = 'Unknown';
Run;

Title 'Unique Customer Accounts';
proc sql;
	select count(*) as Total_Accounts, count(distinct Acctno) as Unique_Accounts from nwf;
quit;

Title 'Total Number of Activated Accounts';
proc sql;
	select count(Acctno) as Activated_Accounts
	from nwf
	where actdt is not null and deactdt is null;
quit;

Title 'Total Number of deactivated Accounts';
proc sql;
	select count(Acctno) as DeActivated_Accounts
	from nwf
	where deactdt is not null;
quit;

Title 'Classifying customers based on their activation status';
Proc Print data=Status_ActDeact(obs=20);
Run;
Proc Freq data=Status_ActDeact;
    tables status;
Run;
