/* babel : Patrick Laug, INRIA, janvier 91 */

#include <stdio.h>

#define MAXLANGUE 10
#define MAXLIGNE 1024

char langue[MAXLANGUE], ligne[MAXLIGNE] ;
int llangue, lligne, sortie = 0 ;

main(argc, argv)
int argc;
char *argv[];
{

   if (argc < 2) {
      fprintf(stderr, "Exemple : babel -F\n") ;
      exit(1) ;
   }

   if (*argv[1] != '-') {
      fprintf(stderr, "babel : la langue ne commence pas par -\n") ;
      exit(1) ;
   }

   llangue = strlen(argv[1]) ;
   if (llangue > MAXLANGUE) {
      fprintf(stderr, "babel : la langue est trop longue\n") ;
      exit(1) ;
   }
   

   strcpy(langue, argv[1]+1) ;
   langue[llangue-1] = ' ' ;

   while (gets(ligne) != NULL) {
      lligne = strlen(ligne) ;
      if (lligne > 72 && strncmp(ligne+72,"#",1) == 0) traiter_ligne() ;
      puts(ligne) ;
   }
   exit(sortie) ;
}

traiter_ligne()
{
   if (ligne[72] != '#' &&  ligne[0] != 'c' && ligne[0] != 'C' ) {
         fprintf(stderr, "\nbabel : pas de # en colonne 73 :\n%s\n", ligne) ;
         sortie = 1 ;
         return ;
   }

   if (  ligne[0] != 'C' && ligne[0] != 'c'   && ligne[0] != ' ') {
         fprintf(stderr, "\nbabel : pas de C ou c ou blanc en colonne 1 :\n%s\n", ligne) ;
      sortie = 1 ;
      return ;
   }

   /* exemple : strncmp("FL ", "F ", 2) */
      ligne[lligne] = ' ' ;
      if (strncmp(langue, "F ", 2) == 0 || strncmp(langue, "FR ", 3) == 0 ){
         if (strncmp(ligne+73,"F ",2) == 0) ligne[0] = ' ' ;
         else {
           if (strncmp(ligne+73,"FR ",3) == 0) ligne[0] = ' ' ;
           else ligne[0] = 'C' ;
	 }
      }
      else {
        if (strncmp(ligne+73,langue,llangue) == 0) ligne[0] = ' ' ;
	else ligne[0] = 'C' ;
      }
      ligne[lligne] = '\0' ;
}




