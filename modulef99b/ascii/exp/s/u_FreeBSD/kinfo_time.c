#include <stdio.h>
#include <time.h>
#include "underscore.h"

void call(kinfo_time) (h,m,s,millis)
int *h,*m,*s,*millis;
{
    time_t timevar;
    struct tm *pttm;

    timevar=time(&timevar);
    pttm = localtime(&timevar);
    *h = pttm->tm_hour;
    *m = pttm->tm_min;
    *s = pttm->tm_sec;
    *millis = 0;
}
      
