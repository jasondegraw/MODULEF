/*         Pour UNIX       */
#include <stdlib.h>
#include "underscore.h"
void call(execc)(com)
char *com ;
{ int i;
/*     printf(" exec_c de \"%s\" \n",com); */
   i=system(com) ;
}
