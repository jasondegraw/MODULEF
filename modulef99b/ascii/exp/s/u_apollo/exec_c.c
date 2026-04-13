#include "underscore.h"  
/*         Pour UNIX       */
call(exec_c)(com)
char *com ;
{
   system(com) ;
}
