#include <string.h>
void bcopy(s1, s2, l)
register char *s1, *s2;
int l;
{
 strncpy(s1,s2,l);
}
