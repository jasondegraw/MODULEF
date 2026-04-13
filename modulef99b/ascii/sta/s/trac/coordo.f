      SUBROUTINE COORDO ( COOR , DCOOR , NSOM , NDIM , NTYP , X )
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :     RECUPERATION DES COORDONNES DES POINTS D'UN MAILLAGE
C ---
C ...................................................................
C PROGRAMMEUR : MEDIONI JEAN-LUC RNUR (DSCIT) 4 NOVEMBRE 1985
C ...................................................................
C LES PARAMETRES :
C ---------------
C ENTREE
C  COOR,DCOOR : LE TABLEAU DES COORDONEES EN SIMPLE OU DOUBLE PRECISION
C  NSOM       : NUMERO DU POINT A RECUPERER
C  NDIM       : DIMENSION DE L ESPACE
C  NTYP       : TYPE DES COORDONNEES:2 REEL,5 DOUBLE PRECISION
C SORTIE
C  X          : COORDONNEES DU POINT DE NUMERO NSOM
C ....................................................................
      DIMENSION X( * )
      DIMENSION COOR( NDIM , * )
      DOUBLE PRECISION DCOOR
      DIMENSION DCOOR( NDIM , * )
C 1 RECUPERATION DANS X(.) DES COORDONNEES DU POINT DE NUMERO NSOM
          IF( NTYP .EQ. 5 ) THEN
C     1-1 CAS DE DEFINITION DOUBLE-PRECISION DES COORDONNEES DES POINTS
             DO 1 I = 1 , NDIM
                 X ( I ) = DCOOR( I , NSOM )
    1        CONTINUE
          ELSE
C     1-2 CAS DE DEFINITION SIMPLE-PRECISION DES COORDONNEES DES POINTS
             IF( NTYP .EQ. 2 ) THEN
                DO 2 I = 1 , NDIM
                   X (I ) = COOR( I , NSOM )
    2           CONTINUE
             END IF
          END IF
      END
