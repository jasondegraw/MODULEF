#include <stdio.h>
#include <time.h>
#include <sys/times.h>
#include "underscore.h"


void call(the_clock) (tclock)
   double *tclock;
{  
   clock_t  tc; /* clock_t  est un unsigned long */
   long tc1; /* clock_t  est un unsigned long */
   struct tms ti;
   tc=clock();
   tc1=times(&ti);
/*   if(tc == -1) */
      *tclock=(double)ti.tms_utime/CLK_TCK;
/*   else  
      *tclock=(double)tc/CLOCKS_PER_SEC;  */
}
      
