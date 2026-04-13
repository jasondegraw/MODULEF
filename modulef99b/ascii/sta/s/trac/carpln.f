      SUBROUTINE CARPLN ( NSOM1 , NSOM2 , PTM , COOR , NDIM , NTYP ,
     +                    AREP , BREP , XRES )
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :     CALCUL DU POINT INTERSECTION D'UNE ARETE AVEC LE PLAN PTM
C ---       DANS LE REPERE LIE AU PLAN
C ......................................................................
C PROGRAMMEUR : MEDIONI JEAN-LUC RNUR (DSCIT) 6 DECEMBRE 1985
C ......................................................................
C LES PARAMETRES :
C ---------------
C ENTREE
C  NSOM1  : 1IER SOMMET DE L'ARETE CONSIDEREE
C  NSOM2  : 2IEME SOMMET DE L'ARETE CONSIDEREE
C  PTM    : PLAN D'EQUATION  PTM(1)*X+PTM(2)*Y+PTM(3)*Z+PTM(4)=0.
C  COOR   : TABLEAU DES COORDONNEES DES NOEUDS DU MAILLAGE
C  NTYP   : TYPE DES COORDONNEES:2 REEL,5 DOUBLE PRECISION
C  NDIM   : DIMENSION DE L ESPACE
C  AREP   : MATRICE DE CHANGEMENT DE BASE DE R A R'
C  BREP   : VECTEUR DE CHANGEMENT D'ORIGINE DE O A O'
C SORTIE
C  XRES   : COORDONNEES DANS LE PLAN DE L'INTERSECTION DE L'ARETE NSOM1-
C           NSOM2 AVEC LE PLAN PTM
C ....................................................................
C                         TABLEAU DES COORDONNEES DU MAILLAGE 3D
      DIMENSION COOR(*)
C                         PLAN DE COUPE
      DIMENSION PTM( 4 )
C                         COORD. DU POINT INTERSECTION ARETE-PLAN
      DIMENSION XRES(*)
C                         X1 COORDONNEES DES NOEUDS NSOM1 ET NSOM2
C                         DANS LE REPERE 3D DE LA SD NOPO .
      DIMENSION X1(3)
C                         XP1 ET XP2 COORD. DES NOEUDS NSOM1 ET NSOM2
C                         DANS LE REPERE LIE AU PLAN .
      DIMENSION XP1(3) , XP2(3)
C                         AREP ET BREP MATRICE DE CHANGEMENT DE REPERE
      DIMENSION AREP(3,3) , BREP(3)
C 1- RECHERCHE DE XP1 ET XP2
C    1-1 RECHERCHE DE X1 DANS LA SD NOPO
      CALL  COORDO ( COOR , COOR , NSOM1 , NDIM , NTYP , X1 )
C    1-2 PASSAGE DE X1 A XP1 PAR CHANGEMENT DE REPERE
      X1( 1 )  = X1( 1 ) - BREP( 1 )
      X1( 2 )  = X1( 2 ) - BREP( 2 )
      X1( 3 )  = X1( 3 ) - BREP( 3 )
      XP1( 1 ) = AREP(1,1)*X1(1) + AREP(1,2)*X1(2) + AREP(1,3)*X1(3)
      XP1( 2 ) = AREP(2,1)*X1(1) + AREP(2,2)*X1(2) + AREP(2,3)*X1(3)
      XP1( 3 ) = AREP(3,1)*X1(1) + AREP(3,2)*X1(2) + AREP(3,3)*X1(3)
C    1-3 RECHERCHE DE X2 DANS LA SD NOPO
      CALL  COORDO ( COOR , COOR , NSOM2 , NDIM , NTYP , X1 )
C    1-4 PASSAGE DE X2 A XP2 PAR CHANGEMENT DE REPERE
      X1( 1 )  = X1( 1 ) - BREP( 1 )
      X1( 2 )  = X1( 2 ) - BREP( 2 )
      X1( 3 )  = X1( 3 ) - BREP( 3 )
      XP2( 1 ) = AREP(1,1)*X1(1) + AREP(1,2)*X1(2) + AREP(1,3)*X1(3)
      XP2( 2 ) = AREP(2,1)*X1(1) + AREP(2,2)*X1(2) + AREP(2,3)*X1(3)
      XP2( 3 ) = AREP(3,1)*X1(1) + AREP(3,2)*X1(2) + AREP(3,3)*X1(3)
C 2- RECHERCHE DE XRES INTERSECTION DU PLAN PTM PAR LA DROITE (XP1,XP2)
C    LE PLAN PTM EST DEFINI PAR Z'= 0. DANS R'
      A2 = XP1(3) / ( XP1(3) - XP2(3) )
      A1 = 1. - A2
      XRES( 1 ) = A1 * XP1( 1 ) + A2 * XP2( 1 )
      XRES( 2 ) = A1 * XP1( 2 ) + A2 * XP2( 2 )
      END
