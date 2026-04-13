#include <stdio.h>
#include <sys/time.h>
/* #include <sys/user.h> */

void day_time__ (tp)
   struct timeval *tp;
{  
   struct timeval tz;

    gettimeofday(tp,&tz);
}
      
