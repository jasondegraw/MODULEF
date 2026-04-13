/* Patrick Laug, INRIA, decembre 90 */
/* lire le fichier des peripheriques */

#include <stdio.h>
#include <string.h>
#include <ctype.h>

/* char *index() ; */
/* int strlen() ; */

#define LIDENT 2000
#define LDES 20000

char tident[LIDENT], *ident ;
char tdes[LDES], *des ;

main(argc, argv)
int argc;
char *argv[];
{

   /* lecture de tident ; remplacement des '\n' par des blancs */
   lecture(tident, LIDENT) ;
   for (ident=tident ; *ident != '\0' ; ident++)
      if (*ident == '\n') *ident = ' ' ;

   /* lecture de tdes */
   /* chaque description commence par "\n\nident " */
   tdes[0] = '\n' ;
   tdes[1] = '\n' ;
   lecture(tdes+2, LDES-2) ;

   /* action selon l'option choisie */
   if (argc < 2) {
      fprintf(stderr, "periph : donnez une option\n") ; exit(1) ;
   }
        if (strcmp(argv[1], "-perfgn") == 0) perfgn() ;
   else if (strcmp(argv[1], "-itrctg") == 0) itrctg() ;
   else if (strcmp(argv[1], "-numero") == 0) numero(atoi(argv[2])) ;
   else {
      fprintf(stderr, "periph : option inconnue : %s\n", argv[1]) ; exit(1) ;
   }
   exit(0) ;
}

lecture(tableau, ltableau)
char *tableau ;
int ltableau ;
/* lecture jusqu'a fin de fichier ou '-' en colonne 1 */
/* les lignes avec un '#' en colonne 1 sont ignorees */
/* les caracteres ':' est isspace() sont remplaces pas des blancs */
/* les blancs de droite sont elimines */
{
   char *pgets, *pnonblanc, *p ;

   pgets = tableau ;

   while (gets(pgets) != NULL) {
      if (*pgets == '-') break ;
      if (*pgets == '#') continue ;

      pnonblanc = pgets-1 ;
      for (p=pgets ; *p != 0 ; p++) {
         if (*p == ':' || isspace(*p)) *p = ' ' ;
         else pnonblanc = p ;
      }
      *(++pnonblanc) = '\n' ;
      *(++pnonblanc) = '\0' ;

      pgets = pnonblanc ;
      if (pgets > tableau+ltableau-100) {
         fprintf(stderr, "periph : debordement de tableau\n") ; exit(1) ;
      }
   }
   *pgets = '\0' ;
}

numero(n)
int n ;
{
   for (ident_prem() ; ident_test() ; ident_suivant()) {
      des_chercher() ;
      des_imp(n) ;
   }
}

perfgn()
{
   int iident, nident ;
   char *param = "INSTRU,V1,V2,V3,I1,I2,I3,ICH,STRING" ;

   nident = ident_nombre() ;
   printf("      SUBROUTINE PERFGN(%s)\n", param) ;
   printf("      INTEGER INSTRU,I1,I2,I3,ICH(*)\n") ;
   printf("      REAL V1(*),V2(*),V3(*)\n") ;
   printf("      CHARACTER*(*) STRING\n") ;
   printf("C \n") ;
/*   printf("C    VARIABLES COMMUNES A F3D\n") ;
   printf("C     IDEVIC PERIPHERIQUE EN ENTREE\n") ;
   printf("C     IDEVIN PERIPHERIQUE EN SORTIE\n") ;
   printf("C     IDRAW=TYPE DE TRACE DES LIGNES\n") ;
   printf("C     EPAIS = EPAISSEUR DU TRAIT EN MILLIMETRES\n") ;
   printf("C     WITHN3 DEFINI LE CONE DE CLIPPING\n") ;
   printf("C     WITHN3(1)=ALPHA\n") ;
   printf("C     WITHN3(2)=BETA\n") ;
   printf("C     WITHN3(5)=ZMIN\n") ;
   printf("C     WITHN3(6)=ZMAX\n") ;
   printf("C     ONTO  FENETRE UTILISATEUR\n") ;
   printf("C     WITHN  MASQUE UTILISATEUR\n") ;
   printf("C     MASQ FENETRE EFFECTIVE SUR L'ECRAN (VOIR QNUMSQ)\n") ;
   printf("C     FPERS=TRUE  SI PERSPECTIVE\n") ;
   printf("C     FCLIP=TRUE  SI CLIPING SUR L'ECRAN\n") ;
   printf("C     FCLIP3=TRUE SI CLIPING EN 3D APRES UNE PERSPECTIVE\n") ;
   printf("C     INDNAM=INDEX DE LA PILE DES NOMS DE SEGMENTS\n") ;
   printf("C     NAMSTK=PILE DES NOMS DE SEGMENTS\n") ;
   printf("C     MAXSTK=HAUTEURE MAXI DE LA PILE DES NOMS DE SEGMENTS\n") ;
   printf("C     MATSTK  PILE DES MATRICES DE TRANSFORMATIONS\n") ;
   printf("C     INDSTK  INDEX DU SOMMET DE PILE\n") ;
   printf("C     ASSTK=PILE DES DES DESIGNATIONS\n") ;
   printf("C     MAXAS=TAILLE DE ASSTK\n") ;
   printf("C     INDAS=INDES DE ASSTK\n") ;
   printf("C     MATSCE  MATRICE DE SCALING SUR L'ECRAN\n") ;
   printf("C     P1,P2 SEGMENT UTILISATEUR A PROJETTER SUR L'ECRAN\n") ;
   printf("C     PLAST  DERNIERE POSITION EN ESPACE UTILISATEUR 3D UNIQUEMENT\n") ;
   printf("C     PLAST2 DERNIERE POSITION EN ESPACE UTILISATEUR 2D UNIQUEMENT\n") ;
   printf("C     M1 ET M2  MATRICES RESULTANTES DE TOUTES LES TRANSFORMATIONS\n") ;
   printf("C            A EFFECTUER POUR PROJETTER SUR L'ECRAN (VOIR PREPAR)\n") ;
   printf("C     FREJET  TRUE SI REJET DE LA LIGNE PAR LES ALGORITHMES DE DECOUPAGE\n") ;
   printf("C     FCLIPZ  TRUE SI DECOUPAGE 3D EN Z\n") ;
   printf("C     FCLPP2 TRUE SI DECOUPAGE DU 2 IEM POINT DU SEGMENT PAR DECOUPAGE 2\n") ;
   printf("C     FCLPP3 TRUE SI DECOUPAGE DU 2 IEM POINT DU SEGMENT PAR DECOUPAGE C\n") ;
   printf("C     FSTERE TRUE SI VISION EN STEREO (UNIQUEMENT EN 3D)\n") ;
   printf("C     ECART ECART PUPILLAIRE DANS L'ESPACE UTILISATEUR\n") ;
   printf("C          \n") ;
   printf("C \n") ;
   printf("C     MATSCE :MATRICE TANSFORMATION COORD. UTILISATEUR COORD. ECRAN\n") ;
   printf("      COMMON/F3D1/M1(4,4),M2(4,4),MASQ(4),MATSCE(4,4)\n") ;
   printf("       REAL M1,M2,MASQ,MATSCE\n") ;
   printf("C \n") ;
   printf("      COMMON/F3D2/MATSTK(4,4,8),INDSTK\n") ;
   printf("       REAL MATSTK\n") ;
   printf("       INTEGER INDSTK\n") ;
   printf("C \n") ;
   printf("      COMMON/F3D3/FCLIP,FPERS,FCLIP3,FREJET\n") ;
   printf("       LOGICAL FCLIP,FPERS,FCLIP3,FREJET\n") ;
   printf("C \n") ;
   printf("      COMMON/F3D4/P1(4),P2(4),PLAST(3)\n") ;
   printf("       REAL P1,P2,PLAST\n") ;
   printf("C \n") ;
   printf("      COMMON/F3D5/WITHN(4),ONTO(4),WITHN3(6)\n") ;
   printf("       REAL WITHN,ONTO,WITHN3\n") ;
   printf("C \n") ;
   printf("      COMMON/F3D6/IDEVIC\n") ;
   printf("       INTEGER IDEVIC\n") ;
   printf("C \n") ;
   printf("      COMMON/F3D7/FCLIPZ\n") ;
   printf("       LOGICAL FCLIPZ\n") ;
   printf("C \n") ;
   printf("      COMMON/F3D8/IDRAW\n") ;
   printf("       INTEGER IDRAW\n") ;
   printf("             \n") ;
   printf("      COMMON/F3D9/FCLPP2,FCLPP3\n") ;
   printf("      LOGICAL FCLPP2,FCLPP3\n") ;
   printf(" \n") ;
   printf("      COMMON/F3D10/IDEVIN,WITHNI(4),ONTOI(4)\n") ;
   printf("      INTEGER IDEVIN\n") ;
   printf("      REAL WITHNI,ONTOI\n") ;
   printf("                \n") ;
   printf("C \n") ;
   printf("      COMMON/F3D12/INDNAM,NAMSTK(10),MAXSTK\n") ;
   printf("       INTEGER INDNAM,NAMSTK,MAXSTK\n") ;
   printf("C \n") ;
   printf("      COMMON/F3D13/SCREEN(4),PLAST2(2)\n") ;
   printf("       REAL SCREEN,PLAST2\n") ;
   printf("C \n") ;
   printf("      COMMON/F3D14/EPAIS\n") ;
   printf("       REAL EPAIS\n") ;
   printf("C \n") ;
   printf("      COMMON/F3D15/INDAS,MAXAS,ASSTK(10)\n") ;
   printf("       INTEGER INDAS,MAXAS,ASSTK\n") ;
   printf("C \n") ;
   printf("      COMMON/F3D16/SHNT3,SHNT2\n") ;
   printf("       LOGICAL SHNT3,SHNT2\n") ;
   printf("C \n") ;
   printf("      COMMON/F3D17/TAILTX,SENSTX,ITENS,ICLIG,ICOUL\n") ;
   printf("       INTEGER ITENS,ICLIG,ICOUL\n") ;
   printf("       REAL TAILTX,SENSTX       \n") ;
   printf("C \n") ;
   printf("      COMMON/F3D18/NOM6C(3)\n") ;
   printf("       INTEGER NOM6C\n") ;
   printf("C \n") ;
   printf("      COMMON/F3DSTR/FSTERE,ECART\n") ;
   printf("       LOGICAL FSTERE\n") ;
   printf("       REAL ECART\n") ;
   printf("        \n") ;
   printf("      COMMON/HIDF3D/INUHID\n") ;
   printf("      INTEGER INUHID\n") ;
   printf("C \n") ;
   printf("      COMMON/F3D3TX/TXTAIL,TXSENS,TXJEUX\n") ;
   printf("      REAL TXTAIL,TXSENS\n") ;
   printf("      INTEGER TXJEUX\n") ;
   printf("C \n") ; */

   printf("      INCLUDE 'data_f3d.ins'\n") ;
   printf("C\n") ;

   goto_calcule(nident, "IDEVIC") ;
   printf("C\n") ;
   printf("C CAS OU IDEVIC EST EGAL A 0\n") ;
   printf("      IF (IDEVIC.EQ.0) THEN\n") ;
   printf("         ICH(1) = %d\n", nident) ;
   printf("         RETURN\n") ;
   printf("      END IF\n") ;
         
   if (nident == 0)
      printf("C CAS OU IDEVIC EST DIFFERENT DE 0\n") ;
   else
      printf("C CAS OU IDEVIC N'EST PAS COMPRIS ENTRE 0 ET %d\n", nident) ;
   printf("      CALL PERIFX(%s)\n", param) ;
   printf("      RETURN\n") ;
   if (nident != 0) {
      printf("C\n") ;
      printf("C CAS OU IDEVIC EST COMPRIS ENTRE 1 ET %d\n", nident) ;
   }
   iident = 0 ;
   for (ident_prem() ; ident_test() ; ident_suivant()) {
      des_chercher() ;
      printf("C\nC ") ;
      des_imp(2) ;
      printf("%5d CALL ", ++iident) ;
      des_imp(4) ;
      printf("(%s)\n      RETURN\n", param) ;
   }
   printf("      END\n") ;
}

itrctg()
{
   int iident, nident ;
   char *param = "INSTRU,T1,T2,T3,IT1,IT2,IT3,STRING" ;

   nident = ident_nombre() ;
   printf("      SUBROUTINE ITRCTG(%s)\n", param) ;
   printf("      INTEGER INSTRU,IT1(*),IT2(*),IT3(*)\n") ;
   printf("      REAL T1(*),T2(*),T3(*)\n") ;
   printf("      CHARACTER *(*)STRING\n") ;
   printf("C \n") ;
/*   printf("C    VARIABLES COMMUNES A F3D\n") ;
   printf("C     IDEVIC PERIPHERIQUE EN ENTREE\n") ;
   printf("C     IDEVIN PERIPHERIQUE EN SORTIE\n") ;
   printf("C     IDRAW=TYPE DE TRACE DES LIGNES\n") ;
   printf("C     EPAIS = EPAISSEUR DU TRAIT EN MILLIMETRES\n") ;
   printf("C     WITHN3 DEFINI LE CONE DE CLIPPING\n") ;
   printf("C     WITHN3(1)=ALPHA\n") ;
   printf("C     WITHN3(2)=BETA\n") ;
   printf("C     WITHN3(5)=ZMIN\n") ;
   printf("C     WITHN3(6)=ZMAX\n") ;
   printf("C     ONTO  FENETRE UTILISATEUR\n") ;
   printf("C     WITHN  MASQUE UTILISATEUR\n") ;
   printf("C     MASQ FENETRE EFFECTIVE SUR L'ECRAN (VOIR QNUMSQ)\n") ;
   printf("C     FPERS=TRUE  SI PERSPECTIVE\n") ;
   printf("C     FCLIP=TRUE  SI CLIPING SUR L'ECRAN\n") ;
   printf("C     FCLIP3=TRUE SI CLIPING EN 3D APRES UNE PERSPECTIVE\n") ;
   printf("C     INDNAM=INDEX DE LA PILE DES NOMS DE SEGMENTS\n") ;
   printf("C     NAMSTK=PILE DES NOMS DE SEGMENTS\n") ;
   printf("C     MAXSTK=HAUTEURE MAXI DE LA PILE DES NOMS DE SEGMENTS\n") ;
   printf("C     MATSTK  PILE DES MATRICES DE TRANSFORMATIONS\n") ;
   printf("C     INDSTK  INDEX DU SOMMET DE PILE\n") ;
   printf("C     ASSTK=PILE DES DES DESIGNATIONS\n") ;
   printf("C     MAXAS=TAILLE DE ASSTK\n") ;
   printf("C     INDAS=INDES DE ASSTK\n") ;
   printf("C     MATSCE  MATRICE DE SCALING SUR L'ECRAN\n") ;
   printf("C     P1,P2 SEGMENT UTILISATEUR A PROJETTER SUR L'ECRAN\n") ;
   printf("C     PLAST  DERNIERE POSITION EN ESPACE UTILISATEUR 3D UNIQUEMENT\n") ;
   printf("C     PLAST2 DERNIERE POSITION EN ESPACE UTILISATEUR 2D UNIQUEMENT\n") ;
   printf("C     M1 ET M2  MATRICES RESULTANTES DE TOUTES LES TRANSFORMATIONS\n") ;
   printf("C            A EFFECTUER POUR PROJETTER SUR L'ECRAN (VOIR PREPAR)\n") ;
   printf("C     FREJET  TRUE SI REJET DE LA LIGNE PAR LES ALGORITHMES DE DECOUPAGE\n") ;
   printf("C     FCLIPZ  TRUE SI DECOUPAGE 3D EN Z\n") ;
   printf("C     FCLPP2 TRUE SI DECOUPAGE DU 2 IEM POINT DU SEGMENT PAR DECOUPAGE 2\n") ;
   printf("C     FCLPP3 TRUE SI DECOUPAGE DU 2 IEM POINT DU SEGMENT PAR DECOUPAGE C\n") ;
   printf("C     FSTERE TRUE SI VISION EN STEREO (UNIQUEMENT EN 3D)\n") ;
   printf("C     ECART ECART PUPILLAIRE DANS L'ESPACE UTILISATEUR\n") ;
   printf("C          \n") ;
   printf("C \n") ;
   printf("C     MATSCE :MATRICE TANSFORMATION COORD. UTILISATEUR COORD. ECRAN\n") ;
   printf("      COMMON/F3D1/M1(4,4),M2(4,4),MASQ(4),MATSCE(4,4)\n") ;
   printf("       REAL M1,M2,MASQ,MATSCE\n") ;
   printf("C \n") ;
   printf("      COMMON/F3D2/MATSTK(4,4,8),INDSTK\n") ;
   printf("       REAL MATSTK\n") ;
   printf("       INTEGER INDSTK\n") ;
   printf("C \n") ;
   printf("      COMMON/F3D3/FCLIP,FPERS,FCLIP3,FREJET\n") ;
   printf("       LOGICAL FCLIP,FPERS,FCLIP3,FREJET\n") ;
   printf("C \n") ;
   printf("      COMMON/F3D4/P1(4),P2(4),PLAST(3)\n") ;
   printf("       REAL P1,P2,PLAST\n") ;
   printf("C \n") ;
   printf("      COMMON/F3D5/WITHN(4),ONTO(4),WITHN3(6)\n") ;
   printf("       REAL WITHN,ONTO,WITHN3\n") ;
   printf("C \n") ;
   printf("      COMMON/F3D6/IDEVIC\n") ;
   printf("       INTEGER IDEVIC\n") ;
   printf("C \n") ;
   printf("      COMMON/F3D7/FCLIPZ\n") ;
   printf("       LOGICAL FCLIPZ\n") ;
   printf("C \n") ;
   printf("      COMMON/F3D8/IDRAW\n") ;
   printf("       INTEGER IDRAW\n") ;
   printf("             \n") ;
   printf("      COMMON/F3D9/FCLPP2,FCLPP3\n") ;
   printf("      LOGICAL FCLPP2,FCLPP3\n") ;
   printf(" \n") ;
   printf("      COMMON/F3D10/IDEVIN,WITHNI(4),ONTOI(4)\n") ;
   printf("      INTEGER IDEVIN\n") ;
   printf("      REAL WITHNI,ONTOI\n") ;
   printf("                \n") ;
   printf("C \n") ;
   printf("      COMMON/F3D12/INDNAM,NAMSTK(10),MAXSTK\n") ;
   printf("       INTEGER INDNAM,NAMSTK,MAXSTK\n") ;
   printf("C \n") ;
   printf("      COMMON/F3D13/SCREEN(4),PLAST2(2)\n") ;
   printf("       REAL SCREEN,PLAST2\n") ;
   printf("C \n") ;
   printf("      COMMON/F3D14/EPAIS\n") ;
   printf("       REAL EPAIS\n") ;
   printf("C \n") ;
   printf("      COMMON/F3D15/INDAS,MAXAS,ASSTK(10)\n") ;
   printf("       INTEGER INDAS,MAXAS,ASSTK\n") ;
   printf("C \n") ;
   printf("      COMMON/F3D16/SHNT3,SHNT2\n") ;
   printf("       LOGICAL SHNT3,SHNT2\n") ;
   printf("C \n") ;
   printf("      COMMON/F3D17/TAILTX,SENSTX,ITENS,ICLIG,ICOUL\n") ;
   printf("       INTEGER ITENS,ICLIG,ICOUL\n") ;
   printf("       REAL TAILTX,SENSTX       \n") ;
   printf("C \n") ;
   printf("      COMMON/F3D18/NOM6C(3)\n") ;
   printf("       INTEGER NOM6C\n") ;
   printf("C \n") ;
   printf("      COMMON/F3DSTR/FSTERE,ECART\n") ;
   printf("       LOGICAL FSTERE\n") ;
   printf("       REAL ECART\n") ;
   printf("        \n") ;
   printf("      COMMON/HIDF3D/INUHID\n") ;
   printf("      INTEGER INUHID\n") ;
   printf("C \n") ;
   printf("      COMMON/F3D3TX/TXTAIL,TXSENS,TXJEUX\n") ;
   printf("      REAL TXTAIL,TXSENS\n") ;
   printf("      INTEGER TXJEUX\n") ;
*/
   printf("      INCLUDE 'data_f3d.ins'\n") ;
   printf("C \n") ;
   goto_calcule(nident, "IDEVIN") ;
   printf("C\n") ;
   if (nident != 0)
      printf("C CAS OU IDEVIN N'EST PAS COMPRIS ENTRE 1 ET %d\n", nident) ;
   printf("      CALL  ITRCTX(%s)\n", param) ;
   printf("      RETURN\n") ;
   if (nident != 0) {
      printf("C\n") ;
      printf("C CAS OU IDEVIN EST COMPRIS ENTRE 1 ET %d\n", nident) ;
   }
   iident = 0 ;
   for (ident_prem() ; ident_test() ; ident_suivant()) {
      des_chercher() ;
      printf("C\nC ") ;
      des_imp(2) ;
      printf("%5d CALL ", ++iident) ;
      des_imp(5) ;
      printf("(%s)\n      RETURN\n", param) ;
   }
   printf("      END\n") ;
}

goto_calcule(nident, identifieur)
int nident ;
char *identifieur ;
{
   int iident ;
   if (nident == 0) return ;
   printf("C\n") ;
   printf("C AIGUILLAGE\n") ;
   printf("      GOTO (1") ;
   for (iident=2 ; iident<=nident ; iident++) {
      if (iident%10 == 0) printf(",\n     +   %d", iident) ;
      else           printf(", %d", iident) ;
   }
   printf("), %s\n", identifieur) ;
}

/* From Kernighan, The C Programming language, p. 67 */
int chercher(s, t)    /* return index of t in s, -1 if none */
char s[], t[];
{
   int i, j, k;

   for (i=0 ; s[i]!='\0' ; i++) {
      for (j=i, k=0 ; t[k]!='\0' && s[j]==t[k] ; j++, k++) ;
      if (t[k] == '\0') return(i) ;
   }
   return(-1) ;
}

int ident_nombre()
{
   int iident ;
   char *ident_save, *des_save ;

   ident_save = ident ;
   des_save = des ;

   iident = 0 ;
   for (ident_prem() ; ident_test() ; ident_suivant()) {
      des_chercher() ;
      ++iident ;
   }

   ident = ident_save ;
   des = des_save ;
   return (iident) ;
}

ident_prem()
{
   /* premier caractere non blanc */
   for (ident=tident ; *ident != '\0' ; ident++) if (*ident != ' ') return ;
   ident = NULL ;
}

int ident_test()
{
   return (ident != NULL) ;
}

ident_suivant()
{
   /* premier caractere blanc */
   for (ident++ ; *ident != '\0' ; ident++) if (*ident == ' ') break ;
   if (*ident == '\0') {ident = NULL ; return ;}

   /* premier caractere non blanc */
   for (ident++ ; *ident != '\0' ; ident++) if (*ident != ' ') break ;
   if (*ident == '\0') {ident = NULL ; return ;}
}

des_chercher()
{
   int i ;
   char buffer[100], *pbuffer, *p ;

   /* buffer = "\n\nident " */
   buffer[0] = '\n' ;
   buffer[1] = '\n' ;
   pbuffer = buffer+2 ;
   for (p=ident ; *p != 0 ; p++) {
      *(pbuffer++) = *p ;
      if (*p == ' ') break ;
   }
   *pbuffer = '\0' ;

   /* chercher buffer dans tdes */
   i = chercher(tdes, buffer) ;
   if (i < 0) {
      fprintf(stderr, "periph : %s pas trouve dans : %s\n", buffer+2, tdes) ;
      exit(1) ;
   }
   else des = tdes + i ;
}

des_imp(numero)
int numero ;
{
   int i ;
   char *p, *pdebut ;

   if (numero <= 0) des_imp_erreur(numero) ;

   /* numero == 1 : identifieur */
   pdebut = des + 2 ;
   for (p=pdebut ; *p != '\0' ; p++) if (*p == ' ') break ;
   if (*p == '\0') des_imp_erreur(numero) ;
   if (numero == 1) {
      *p = '\0' ; printf("%s\n", pdebut) ; *p = ' ' ; return ;
   }

   /* numero == 2 : commentaire */
   for (p++ ; *p != '\0' ; p++) if (*p != ' ') break ;
   if (*p == '\0') des_imp_erreur(numero) ;
   pdebut = p ;
   for (p++ ; *p != '\0' ; p++) {
      if (*p == '\n') break ;
      if (islower(*p)) *p = (*p - 'a') + 'A' ;
   }
   if (*p == '\0') des_imp_erreur(numero) ;
   if (numero == 2) {
      *p = '\0' ; printf("%s\n", pdebut) ; *p = '\n' ; return ;
   }

   /* numero == 3 : repertoire */
   for (p++ ; *p != '\0' ; p++) if (*p != ' ') break ;
   if (*p == '\0') des_imp_erreur(numero) ;
   pdebut = p ;
   /* remplacer les '\n' par ' ' */
   for ( ; *p != '\0' ; p++) {
      if (*p == '\n') {
         if (*(p+1) == '\n') break ;
         *p = ' ' ;
      }
   }
   p = pdebut ;
   for (p++ ; *p != '\0' ; p++) if (*p == ' ') break ;
   if (*p == '\0') des_imp_erreur(numero) ;
   if (numero == 3) {
      *p = '\0' ; printf("%s\n", pdebut) ; *p = ' ' ; return ;
   }

   /* numero == 35 : repertoire et la suite */
   if (numero == 35) {
      i = chercher(pdebut, "\n\n") ;
      if (i >= 0) *(pdebut+i) = '\0' ;
      printf("%s\n", pdebut) ; *(pdebut+i) = '\n' ; return ;
   }

   /* numero == 4 : perif* */
   for (p++ ; *p != '\0' ; p++) if (*p != ' ') break ;
   if (*p == '\0') des_imp_erreur(numero) ;
   pdebut = p ;
   for (p++ ; *p != '\0' ; p++) {
      if (*p == ' ') break ;
   }
   if (*p == '\0') des_imp_erreur(numero) ;
   if (numero == 4) {
      *p = '\0' ; des_imp_special(pdebut) ; *p = ' ' ; return ;
   }

   /* numero == 5 : itrct* */
   for (p++ ; *p != '\0' ; p++) if (*p != ' ') break ;
   if (*p == '\0') des_imp_erreur(numero) ;
   pdebut = p ;
   for (p++ ; *p != '\0' ; p++) {
      if (*p == ' ') break ;
   }
   if (*p == '\0') des_imp_erreur(numero) ;
   if (numero == 5) {
      *p = '\0' ; des_imp_special(pdebut) ; *p = ' ' ; return ;
   }

   if (numero >= 6) des_imp_erreur(numero) ;
}

des_imp_erreur(numero)
int numero ;
{
   int i ;

   fprintf(stderr, "periph : erreur dans des_imp(%d)\n", numero) ;
   i = chercher(des+2, "\n\n") ;
   if (i >= 0) *(des+2+i) = '\0' ;
   fprintf(stderr, "%s\n", des+2) ;
   exit(1) ;
}

des_imp_special(chaine)
char *chaine ;
{
   char buffer[100], *pbuffer, *p ;

   pbuffer = buffer ;
   for (p=chaine ; *p != '\0' ; p++) {
      if (*p == '.') break ;
      if (islower(*p)) *(pbuffer++) = (*p - 'a') + 'A' ;
      else             *(pbuffer++) =  *p ;
   }
   if (*p == '\0') des_imp_erreur(45) ;
   *pbuffer = '\0' ;
   printf("%s", buffer) ;
}
