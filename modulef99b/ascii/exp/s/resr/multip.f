      SUBROUTINE MULTIP(IAMA4,LAMA5,IAMA5,AMA6,X, Y,NOEFI,NTDL)
C .....................................................................
C BUT : MULTIPLIER UNE MATRICE AMAT RECTANGULAIRE PAR UN VECTEUR
C ---   X = AMAT*Y     AMAT(NOEFI,NTDL)
C .....................................................................
C PARAMETRES :
C ----------
C
C
C
C ---------------------------------------------------------------------
C PROGRAMMEUR : MARINA VIDRASCU INRIA 1989
C .....................................................................
      DIMENSION IAMA4(0:NOEFI),IAMA5(LAMA5),AMA6(LAMA5),X(NOEFI),
     &          Y(NTDL)
C
      DO 1 IL = 1,NOEFI
         N     = IAMA4(IL)-IAMA4(IL-1)
         X(IL) = SPDOT(N,Y,IAMA5(IAMA4(IL-1)+1),AMA6(IAMA4(IL-1)+1))
  1   CONTINUE
      END
