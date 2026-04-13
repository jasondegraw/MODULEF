      SUBROUTINE TRSOM( NSOM , COOR , NTYP , AREP , BREP , XRES )
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :     CALCUL DES COORDONNEES DANS LE PLAN D'UN SOMMET
C ---
C ......................................................................
C PROGRAMMEUR : MEDIONI JEAN-LUC RNUR (DSCIT) 6 DECEMBRE 1985
C ......................................................................
C LES PARAMETRES :
C ---------------
C ENTREE
C  NSOM   : NUMERO DU SOMMET OU LE CALCUL EST EFFECTUE
C  COOR   : TABLEAU DES COORDONNEES DES NOEUDS DU MAILLAGE
C  NTYP   : TYPE DES COORDONNEES:2 REEL,5 DOUBLE PRECISION
C  AREP   : MATRICE DE CHANGEMENT DE BASE DE R A R'
C  BREP   : VECTEUR DE CHANGEMENT D'ORIGINE DE O A O'
C SORTIE
C  XRES   : COORDONNEES DANS LE PLAN DU SOMMET NSOM
C ....................................................................
      DIMENSION COOR(*)
C                         MATRICES DE CHANGEMENT DE REPERE
      DIMENSION  AREP(3,3),BREP(3)
C                         COORDONNEES TRANSFORMEES
      DIMENSION  XRES(*)
C                         X1 COORDONNEES DES NOEUDS NSOM1 ET NSOM2
C                         DANS LE REPERE 3D DE LA SD NOPO .
      DIMENSION X1(3)
C 1- RECHERCHE DE XP1
C    1-1 RECHERCHE DE X1 DANS LA SD NOPO
      CALL  COORDO ( COOR , COOR , NSOM , 3 , NTYP , X1 )
C    1-2 PASSAGE DE X1 A XP1 PAR CHANGEMENT DE REPERE
      X1( 1 )  = X1( 1 ) - BREP( 1 )
      X1( 2 )  = X1( 2 ) - BREP( 2 )
      X1( 3 )  = X1( 3 ) - BREP( 3 )
      XRES( 1 ) = AREP(1,1)*X1(1) + AREP(1,2)*X1(2) + AREP(1,3)*X1(3)
      XRES( 2 ) = AREP(2,1)*X1(1) + AREP(2,2)*X1(2) + AREP(2,3)*X1(3)
      END
