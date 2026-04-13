#include <stdio.h>
#include <time.h>
#include <sys/user.h>
#include "underscore.h"  

void call(getcputime) (tp)
   struct timeval *tp;
{  
   struct rusage anser;

   getrusage(RUSAGE_SELF, &anser);
   tp->tv_sec = anser.ru_utime.tv_sec;     /* seconds */
   tp->tv_usec = anser.ru_utime.tv_usec;   /* micro seconds */
}
      
