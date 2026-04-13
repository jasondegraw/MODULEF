      SUBROUTINE INVE1D(NTDL,MAT4,AMAT6,LAMAT6,R, Z)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : RESULUTION D'UN SYSTEME LINEAIRE AVEC UNE MATRICE DIAGONALE
C  ---   (LA DIAGONALE D'UNE S.D AMAT SYMETRIQUE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES :
C  ----------
C     ENTREE  :
C     ------
C     NTDL    :  NOMBRE TOTAL DE DEGRES DE LIBERTE
C     MAT4    :  POINTEUR DU COEFFICIENT DIAGONAL   S.D. AMAT
C     AMAT6   :  COEFFICIENTS DE LA MATRICE         S.D. AMAT
C     R       :  SECOND MEMBRE DU SYSTEME
C     SORTIE  :
C     ------
C     Z       :  SOLUTION
C ---------------------------------------------------------------------
C PROGRAMMEUR : MARINA VIDRASCU   INRIA 1989
C ---------------------------------------------------------------------
      DOUBLE PRECISION   AMAT6,R,Z
      DIMENSION MAT4(0:NTDL),AMAT6(LAMAT6),R(NTDL),Z(NTDL)
      DO 1 I = 1,NTDL
         Z(I) = R(I)/AMAT6(MAT4(I))
1     CONTINUE
      END
