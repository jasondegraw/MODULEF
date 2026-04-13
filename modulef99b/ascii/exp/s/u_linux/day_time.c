#include <sys/time.h>
#include <unistd.h>
#include <stdio.h>
/* #include <sys/user.h> */

void day_time__ (tp)
   struct timeval *tp;
{  
  /*    struct timezone tz;*/

    gettimeofday(tp,NULL);
}
      
