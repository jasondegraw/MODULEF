/* getenvc : P. Laug, INRIA, mars 1991
 * permet d'appeler getenv en Fortran
 *       CHARACTER*10 C
 *       INTEGER L
 *       CALL GETENVC('DISPLAY'//CHAR(0), C, LEN(C), L)
 * en sortie, L < 0 si le nom de la variable n'est pas trouve
 *            L > LEN(C) si la valeur de la variable a ete tronque
 */

#include <stdio.h>
#include "underscore.h"

void call(getenvc)(nom, val, lval_admis, lval_trouve)
char *nom, *val ;
int  *lval_admis, *lval_trouve ;
{
   char *ptenv, *getenv() ;
   int i ;

   ptenv = getenv(nom) ;
   if (ptenv == NULL) {
      *lval_trouve = -1 ;
      return ;
   }
   for (i=0 ; *(ptenv+i)!='\0' ; i++)
      if (i<*lval_admis) *(val+i) = *(ptenv+i) ;
   *lval_trouve = i ;
}
