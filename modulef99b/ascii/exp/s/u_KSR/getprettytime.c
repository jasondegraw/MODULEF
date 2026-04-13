#include <stdio.h>
#include <time.h>
#include "underscore.h"

void call(getprettytime) (timeret)
char *timeret;
{
    time_t timevar;
    struct tm *pttm;
    char buffer[14];

    timevar=time(&timevar);
    pttm = localtime(&timevar);
 
    sprintf(buffer,"%02d%02d%02d000000",pttm->tm_hour,
                                  pttm->tm_min,
                                  pttm->tm_sec);
    bcopy (buffer, timeret, 12);
}
      
