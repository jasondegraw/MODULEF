#include <stdio.h>
#include <sys/time.h>
/* #include <sys/user.h>   /*  */
#include "underscore.h"  

void call(day_time) (tp)
   struct timeval *tp;
{  
   struct timezone tz;

    gettimeofday(tp,&tz);

}
      
