#include <stdio.h>        
#include <time.h>
#include "underscore.h"
/* #include <sys/user.h> */

void call(day_time) (tp,tz)
   struct timeval *tp;
   struct timeval *tz;
{  

    gettimeofday(tp,&tz);
}
      
