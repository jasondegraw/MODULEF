      SUBROUTINE RA3Q1V(NUMER,COORP,INDIC,B4,XX,YY,ZZ,SOL,NDIM)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DECOMPOSER L ELEMENT EN TRIANGLES P1 UNIQUEMENT
C  ---
C  PARAMETRES D ENTREE :
C  -------------------
C  COORP   : COORDONNEES DES POINTS
C  B4      : TABLEAU DES SOLUTIONS  AUX NOEUDS
C  PARAMETRES DE SORTIE :
C  ---------------------
C  XX      : ABCISSES DES POINTS P1
C  YY      : LEURS ORDONNEES
C  SOL     : SOLUTIONS DES POINTS P1
C  ....................................................................
C  PROGRAMMEUR  : PL GEORGE ( A.GOLGOLAB )   INRIA  JUILLET 1987
C  ....................................................................
C
      DIMENSION COORP(NDIM,*),B4(3,*),XX(*),YY(*),ZZ(*),SOL(3,*)
     +                   ,INDIC(*)
      DIMENSION NUMQ1(12),COORQ1(3,5),B4Q1(3,5),B5(3)
      DATA NUMQ1/ 1, 2, 5,  2, 3, 5,  3, 4, 5,  4, 1, 5/
C  -----  QUADRANGLE Q1  -----
      X5 = 0.
      Y5 = 0.
      Z5 = 0.
      B5(1) = 0.
      B5(2) = 0.
      IF (NDIM .EQ. 3) B5(3) = 0.
C      ON REMPLIT COORP COMPLETEMENT
      DO 1 J=1,4
         JJ = INDIC(J)
        DO 7 I=1,NDIM
    7     COORQ1(I,J) = COORP(I,JJ)
         DO 5 I = 1 , NDIM
            B4Q1(I,J) = B4(I,JJ)
    5    CONTINUE
         X5 = X5 + COORP(1,JJ) / 4.
         Y5 = Y5 + COORP(2,JJ) / 4.
         IF (NDIM .EQ. 3) Z5 = Z5 + COORP(3,JJ) / 4.
         DO 3 I = 1 , NDIM
            B5(I) = B5(I) + B4(I,JJ) / 4.
    3    CONTINUE
    1 CONTINUE
      COORQ1(1,5) = X5
      COORQ1(2,5) = Y5
      IF (NDIM .EQ. 3) COORQ1(3,5) = Z5
      DO 4 I = 1 , NDIM
         B4Q1(I,5)  = B5(I)
    4 CONTINUE
      DO 2 J=1,4
         JJ = 3 * ( J - 1 ) + 1
         CALL RA3P1V(NUMER,COORQ1,NUMQ1(JJ),B4Q1,XX,YY,ZZ,SOL,NDIM)
         NUMER = NUMER + 3
    2 CONTINUE
      END
