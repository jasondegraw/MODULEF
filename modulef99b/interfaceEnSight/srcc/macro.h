#include <stdio.h>
#include <string.h>

#define MAXELEMTYPES 11

#define Free(ptr) if (ptr) { free(ptr); ptr = NULL;}
