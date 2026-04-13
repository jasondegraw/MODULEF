#include <sys/types.h>
#include <sys/times.h>
#ifdef _HPUX_SOURCE
#include <sys/unistd.h>
#else
#include <unistd.h>
#endif
#include "underscore.h"


void call(the_clock) (tclock)
   double *tclock;
{  
   long   clk_tck=sysconf(_SC_CLK_TCK);
   struct tms  buf;
      
  if (times(&buf)!=-1)
    /* Get system time and user time in micro-seconds. */
     *tclock= (double)buf.tms_utime/clk_tck;
  else
    *tclock= 0.;

}
      
