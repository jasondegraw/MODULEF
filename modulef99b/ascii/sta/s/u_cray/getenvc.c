/* getenvc : P. Laug, INRIA, mars 1991
 * permet d'appeler getenv en Fortran
 *       CHARACTER*10 C
 *       INTEGER L
 *       CALL GETENVC('DISPLAY'//CHAR(0), C, LEN(C), L)
 * en sortie, L < 0 si le nom de la variable n'est pas trouve
 *            L > LEN(C) si la valeur de la variable a ete tronque
 */

#include <stdio.h>
#include <fortran.h>
#include "underscore.h"

void call(getenvc)(nom, val, lval_admis, lval_trouve)
_fcd *nom, *val ;
int  *lval_admis, *lval_trouve ;
{
   char *var = _fcdtocp(nom);
   unsigned varlen = _fcdlen(nom);
   char *cval = _fcdtopcd(val);
   unsigned cvallen = _fcdlen(val);
   char *ptenv, *getenv() ;
   char *t = (char *) malloc(varlen+1);
   int i ;

   if (t == NULL) {
      *lval_trouve = -2 ;
      return ;
   }
   strncpy(t,var, varlen);
   ptenv = getenv(t);
   if (ptenv == NULL) 
   {
       lval_trouve =  -1;
       return;
   }
   for (i=0 ; *ptenv!='\0' && i < *lval_admis; i++) cval++ = *ptenv++;
   *lval_trouve = i;
   for ( ; i<*lval_admis;i++) *cvall++=' ';      
}
