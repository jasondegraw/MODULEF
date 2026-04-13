#include <stdio.h>
#include <time.h>
#include <sys/user.h>
#include "underscore.h"  

void call(day_time) (tp)
   struct timeval *tp;
{  
   struct timeval tz;

    gettimeofday(tp,&tz);
}
      
