      SUBROUTINE RAN3Q2(NPO,NNO,COORP,B4,XX,YY,ZZ,SOL)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                          S.P RAN3Q2
C                          ----------
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DECOMPOSER L ELEMENT EN TRIANGLES P1 UNIQUEMENT
C  ---
C  PARAMETRES D ENTREE :
C  -------------------
C  NPO     : NOMBRE DE POINTS
C  COORP   : COORDONNEES DES POINTS
C  B4      : TABLEAU DES SOLUTIONS AUX NOEUDS
C  PARAMETRES DE SORTIE :
C  ---------------------
C  XX      : ABCISSES DES POINTS P1
C  YY      : LEURS ORDONNEES
C  SOL     : SOLUTIONS DES POINTS P1
C  ....................................................................
C  PROGRAMMEUR  : PL GEORGE  ( A.GOLGOLAB )  INRIA  JUILLET 1987
C  ....................................................................
C
      DIMENSION COORP(3,*),B4(*),XX(*),YY(*),ZZ(*),SOL(*)
      DIMENSION NUMQ2(16),POIDS(8)
      DATA NUMQ2/ 1, 5, 9, 8,  5, 2, 6, 9,  6, 3, 7, 9,  7, 4, 8, 9/
      DATA POIDS/ 4* -.25 , 4* .5/
C
      IF ( NPO .NE. 4 ) GO TO 2
C  ----  QUADRANGLE Q2 DROIT  ----
      NPO1 = NPO + 1
C      ON REMPLIT COORP COMPLETEMENT
      DO 1 J=NPO1,8
         K1 = J - NPO
         K2 = K1 + 1
         IF ( K2 .GT. NPO ) K2 = 1
         COORP(1,J) = 0.5 * ( COORP(1,K1) + COORP(1,K2) )
         COORP(2,J) = 0.5 * ( COORP(2,K1) + COORP(2,K2) )
         COORP(3,J) = 0.5 * ( COORP(3,K1) + COORP(3,K2) )
    1 CONTINUE
    2 CONTINUE
C  ----  QUADRANGLE Q2 DROIT OU COURE  ----
      COORP(1,9) = 0.
      COORP(2,9) = 0.
      COORP(3,9) = 0.
      DO 4 J=1,8
         COORP(1,9) = COORP(1,9) + COORP(1,J) * POIDS(J)
         COORP(2,9) = COORP(2,9) + COORP(2,J) * POIDS(J)
         COORP(3,9) = COORP(3,9) + COORP(3,J) * POIDS(J)
    4 CONTINUE
      IF (NNO .EQ. 8) THEN
         B4(9) = 0
         DO 41 JJ = 1 ,8
           B4(9)      = B4(9)   + B4(JJ) * POIDS(JJ)
   41    CONTINUE
      ENDIF
      NUMER = 0
      DO 5 J=1,4
         JJ = 4 * ( J - 1 ) + 1
         CALL RAN3Q1(NUMER,COORP,NUMQ2(JJ),B4,XX,YY,ZZ,SOL)
    5 CONTINUE
      END
