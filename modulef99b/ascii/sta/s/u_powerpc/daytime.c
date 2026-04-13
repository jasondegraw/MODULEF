#include <stdio.h>
#include <sys/time.h>
/* #include <sys/user.h> */

void daytime_ (tp)
   struct timeval *tp;
{  
   struct timeval tz;

    gettimeofday(tp,&tz);
}
      
