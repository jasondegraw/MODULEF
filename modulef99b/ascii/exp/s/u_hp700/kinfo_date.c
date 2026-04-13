#include <stdio.h>
#include <time.h>
#include "underscore.h"

void call(kinfo_date) (a,m,j)
int *a,*m,*j;
{
    time_t timevar;
    struct tm *pttm;

    timevar=time(&timevar);
    pttm = localtime(&timevar);
 
    *a = pttm->tm_year;
    *m = pttm->tm_mon+1;
    *j = pttm->tm_mday ;
}
      
