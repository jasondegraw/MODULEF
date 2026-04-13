      SUBROUTINE CORDRO(X1,Y1,X2,Y2,ALPHA,BETA,GAMMA)
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : EQUATION DE LA DROITE PASSANT PAR LES 2 POINTS DONNES
C     ---
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. GEORGE
C     ................................................................
      ALPHA = Y2 - Y1
      BETA  = X1 - X2
      GAMMA = Y1*(X2-X1) - X1*(Y2-Y1)
      END
