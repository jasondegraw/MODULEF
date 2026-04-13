      SUBROUTINE RTAB1B ( M , NOSD , VX , NOMT , VXMIN , VXMAX )
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : RECUPERATION DU TABLEAU 1 ASSOCIE A B
C ---
C PARAMETRES D ENTREE :
C ---------------------
C M      : SUPER-TABLEAU
C NOSD   : TABLEAU DECRIVANT LES TABLEAUX A SUIVRE DANS UNE SD
C PARAMETRES DE SORTIE :
C ----------------------
C VX     : TABLEAU DESCRIPTIF DES TABLEAUX ASSOCIES
C NOMT   : NOM DU TABLEAU 1 ASSOCIEE A LA SD B
C VXMIN  : PREMIERE VALEUR DU TABLEAU VX
C VXMAX  : DERNIERE VALEUR DU TABLEAU VX
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMEUR: JEAN-LUC MEDIONI 20 NOVEMBRE 1985
C ......................................................................
C DECLARATION DU SUPER-TABLEAU
      DIMENSION M(*)
      DIMENSION VX(*) , NOSD(*)
      CHARACTER*4 CHAR4
      COMMON/ COMCHA /IELEM,LINDIC,IEQU1,NEQU1,NDSMT,NDT,NTAB4,IFLEC,
     +                VALMI1,VALMA1,SHRINK,RAPORT,FLECHE,VMI1,VMA1
C                       NOM DU TABLEAU ASSOCIE
      NOMT = NOSD ( 1 )
C                       NOMBRE DE MOTS DE CE TABLEAU
      LONG = NOSD ( 3 )
C                       TYPE DU TABLEAU ( REEL , ENTIER ....)
      NTYP = NOSD ( 4 )
C  RECHERCHE DE L'ADRESSE DU TABLEAU DE NOM NOMT DANS M
      CALL TROUVE( NTYP , CHAR4(NOMT) , IA1 , LE , N , M )
C  TRANSFERT DES VALEURS DU TABLEAU ANNEXE DANS VX
      DO 1 I= 1 , LONG
         VX ( I ) = ANALB4 (  NDSMT , I , 1 , NTYP ,
     +              M(IA1) , M(IA1) , M(IA1) , M(IA1) , M(IA1) )
    1 CONTINUE
C  RECUPERATION DES VALEURS LIMITES DU TABLEAU VX
         VXMIN  = VX(  1   )
         VXMAX  = VX( LONG )
      END
