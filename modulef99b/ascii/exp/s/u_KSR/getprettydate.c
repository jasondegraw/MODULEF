#include <stdio.h>
#include <time.h>
#include "underscore.h"

void call(getprettydate) (date)
char *date;
{
    time_t timevar;
    struct tm *pttm;
    char buffer[8];

    timevar=time(&timevar);
    pttm = localtime(&timevar);
 
    sprintf(buffer,"%02d%02d%02d",pttm->tm_year % 100,
                                  pttm->tm_mon+1,
                                  pttm->tm_mday);
    bcopy (buffer, date, 6);
}
      
