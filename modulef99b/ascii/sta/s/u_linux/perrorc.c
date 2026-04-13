/*         Pour UNIX       */
#include <errno.h>
#include "underscore.h"
void call(perrorc)(com)
char *com ;
{ int i;
/*     printf(" exec_c de \"%s\" \n",com); */
   perror(com) ;
}
