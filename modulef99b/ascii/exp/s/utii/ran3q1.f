      SUBROUTINE RAN3Q1(NUMER,COORP,INDIC,B4,XX,YY,ZZ,SOL)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                          S.P RAN3Q1
C                          ----------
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
      DIMENSION COORP(3,*),B4(*),XX(*),YY(*),ZZ(*),SOL(*),INDIC(*)
      DIMENSION NUMQ1(12),COORQ1(3,5),B4Q1(5)
      DATA NUMQ1/ 1, 2, 5,  2, 3, 5,  3, 4, 5,  4, 1, 5/
C  -----  QUADRANGLE Q1  -----
      X5 = 0.
      Y5 = 0.
      Z5 = 0.
      B5 = 0.
C      ON REMPLIT COORP COMPLETEMENT
      DO 1 J=1,4
         JJ = INDIC(J)
         COORQ1(1,J) = COORP(1,JJ)
         COORQ1(2,J) = COORP(2,JJ)
         COORQ1(3,J) = COORP(3,JJ)
         B4Q1(J)     = B4(JJ)
         X5 = X5 + COORP(1,JJ) / 4.
         Y5 = Y5 + COORP(2,JJ) / 4.
         Z5 = Z5 + COORP(3,JJ) / 4.
         B5 = B5 + B4(JJ) / 4.
    1 CONTINUE
      COORQ1(1,5) = X5
      COORQ1(2,5) = Y5
      COORQ1(3,5) = Z5
      B4Q1(5)     = B5
      DO 2 J=1,4
         JJ = 3 * ( J - 1 ) + 1
         CALL RAN3P1(NUMER,COORQ1,NUMQ1(JJ),B4Q1,XX,YY,ZZ,SOL)
         NUMER = NUMER + 3
    2 CONTINUE
      END
