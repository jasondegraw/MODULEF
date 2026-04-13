      SUBROUTINE RANGQ5(NUMER,COORP,B4,XX,YY,SOL)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                          S.P RANGQ1
C                          ----------
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DECOMPOSER L ELEMENT (QUAD 5NOE) EN TRIANGLES P1 UNIQUEMENT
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
C  PROGRAMMEUR  : MODULEF-INRIA 04/89
C  ....................................................................
C
      DIMENSION COORP(2,*),B4(*),XX(*),YY(*),SOL(*)
      DIMENSION NUMQ1(12),COORQ1(2,5),B4Q1(5)
      DATA NUMQ1/ 1, 2, 5,  2, 3, 5,  3, 4, 5,  4, 1, 5/
C  -----  QUADRANGLE Q1  -----
C      X5 = 0.     OPTIM
C      Y5 = 0.    OPTIM
C      ON REMPLIT COORP COMPLETEMENT
      DO 1 J=1,4
         COORQ1(1,J) = COORP(1,J)
         COORQ1(2,J) = COORP(2,J)
         B4Q1(J)     = B4(J)
    1 CONTINUE
C     INTERSECTION DES DIAGONALES POUR QUAD 5NOE
      X31=COORP(1,3)-COORP(1,1)
      Y31=COORP(2,3)-COORP(2,1)
      X42=COORP(1,4)-COORP(1,2)
      Y42=COORP(2,4)-COORP(2,2)
      DIV1 = 1.D0/(Y31*X42-Y42*X31)
      X5=(COORP(1,1)*Y31*X42-COORP(1,2)*Y42*X31+
     &   (COORP(2,2)-COORP(2,1))*X31*X42)*DIV1
      Y5=(COORP(2,2)*Y31*X42-COORP(2,1)*Y42*X31-
     &   (COORP(1,2)-COORP(1,1))*Y31*Y42)*DIV1
C     VALEUR DE LA SOLUTION AU 5IEME NOEUD
      B4Q1(5)=B4(5)
      COORQ1(1,5) = X5
      COORQ1(2,5) = Y5
      DO 2 J=1,4
         JJ = 3 * ( J - 1 ) + 1
         CALL RANGP1(NUMER,COORQ1,NUMQ1(JJ),B4Q1,XX,YY,SOL)
         NUMER = NUMER + 3
    2 CONTINUE
      END
