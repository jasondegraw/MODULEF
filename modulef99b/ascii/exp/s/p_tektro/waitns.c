#include "underscore.h"  
/*         Pour UNIX   attente de t secondes    */
call(waitns)(t)
int* t;
{
   sleep(*t) ;
}
