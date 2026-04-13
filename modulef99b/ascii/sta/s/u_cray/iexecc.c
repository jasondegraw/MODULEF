#include <stdlib.h>
#include <fortran.h>
#include "underscore.h"

int call(iexecc)(fcd)
     _fcd fcd ;
     
{
    
    int rv;
    char *s, *t;
    unsigned len;
    
    s = _fcdtocp(fcd);
    len = _fcdlen(fcd);
    t = (char *) malloc(len+1);
    if (t == NULL) return -1 ;
    strncpy (t, s, len);
    rv = system(t);
    free(t);
    return rv;
}
