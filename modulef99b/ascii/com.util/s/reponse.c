/* reponse : Patrick Laug, INRIA, juin 87 */

/* Exemple :
   if reponse 'Voulez-vous continuer' non
   then exit
   fi
*/

#include <stdio.h>

main(argc,argv)
int argc;
char *argv[];
{
   char ligne[80] ;
   int sortie ;

   printf("%s ? ", argv[1]) ;

   for (;;) {
      gets(ligne) ;
      if (strcmp(ligne,"oui") == 0) {sortie = 0 ; break ;}
      if (strcmp(ligne,"o"  ) == 0) {sortie = 0 ; break ;}
      if (strcmp(ligne,"yes") == 0) {sortie = 0 ; break ;}
      if (strcmp(ligne,"y"  ) == 0) {sortie = 0 ; break ;}
      if (strcmp(ligne,"non") == 0) {sortie = 1 ; break ;}
      if (strcmp(ligne,"n"  ) == 0) {sortie = 1 ; break ;}
      if (strcmp(ligne,"no" ) == 0) {sortie = 1 ; break ;}
      printf("oui ou non ? ") ;
   }

   if (argc>=3 && argv[2][0]=='n') exit (1-sortie) ;
   exit (sortie) ;
}

