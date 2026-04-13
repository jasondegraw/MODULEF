/* gethost : Francois ARMENGAUD - LIX Novembre 90
 *
 * FONCTION APPELANT gethostname de la librairie libc.a 
 *
 */

#include <stdio.h>
#include "underscore.h"


void call(gethost)(host)
char *host;
{
   char *gethostname() ;
   char name[80];

   if (gethostname (name, 80) != (int) NULL)
   {
      fprintf(stderr, "gethost : espace memoire insuffisant: \n") ;
      call(tilt)() ;
   }
   bcopy (name, host, strlen(name));
}
