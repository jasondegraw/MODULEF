      SUBROUTINE CNDPLN (COOR , APPL , PTM , NOMAX , NTYP , EPS , NDIM )
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :     CALCUL DE LA DISTANCE ALGEBRIQUE DES NOEUDS D'UN MAILLAGE
C ---       A UN PLAN ( POUR UNE DROITE EN 2D METTRE PTM(3) A ZERO)
C ......................................................................
C PROGRAMMEUR : MEDIONI JEAN-LUC RNUR (DSCIT) 6 DECEMBRE 1985
C ......................................................................
C LES PARAMETRES :
C ---------------
C ENTREE
C  COOR   : LE TABLEAU DES COORDONEES EN SIMPLE OU DOUBLE PRECISION
C  PTM    : PLAN D'EQUATION  PTM(1)*X+PTM(2)*Y+PTM(3)*Z+PTM(4)=0.
C           DROITE (CAS 2D) D'EQUATION  PTM(1)*X+PTM(2)*Y+PTM(4)=0.
C  NOMAX  : NOMBRE DE NOEUDS DU MAILLAGE
C  NTYP   : TYPE DES COORDONNEES:2 REEL,5 DOUBLE PRECISION
C  EPS    : VALEUR D'EQUIVALENCE A 0.
C  NDIM   : DIMENSION DE L ESPACE
C SORTIE
C  APPL   : TABLEAU DES MESURES ALGEBRIQUES A CHAQUE NOEUD
C ....................................................................
      DIMENSION COOR(*)
      DIMENSION APPL(*)
C
      DIMENSION PTM( 4 )
      DIMENSION X(3)
C 1- INITIALISATION A ZERO DE X(3) POUR LE CAS 2D
      X(3) =0.
C 2- CALCUL DE LA MESURE ALGEBRIQUE EN CHAQUE POINT
      DO 1 I = 1 , NOMAX
         CALL COORDO ( COOR , COOR , I , NDIM , NTYP , X )
         APPL(I) = PTM(1)*X(1) + PTM(2)*X(2) + PTM(3)*X(3) + PTM(4)
         IF ( ABS(APPL(I)) .LT. EPS ) APPL(I) = 0.
    1 CONTINUE
      END
