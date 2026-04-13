#include <stdio.h>
#include <time.h>
#include <sys/user.h>
#include "underscore.h"  

void call(gettimeoftheday) (tp)
   struct timeval *tp;
{  
   struct timeval tz;

    gettimeofday(tp,&tz);
}
      
