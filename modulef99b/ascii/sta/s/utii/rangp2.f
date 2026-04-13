      SUBROUTINE RANGP2(NPO,COORP,B4,XX,YY,SOL)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                          S.P RANGP2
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
C  PROGRAMMEUR  : PL GEORGE  INRIA  02/83
C  ....................................................................
C
      DIMENSION COORP(2,*),B4(*),XX(*),YY(*),SOL(*)
      DIMENSION NUMP2(12)
      DATA NUMP2/ 1, 4, 6,  4, 2, 5,  5, 3, 6,  4, 5, 6/
C
      IF ( NPO .NE. 3 ) GO TO 2
C  ----  TRIANGLE  P2 DROIT  ----
      NPO1 = NPO + 1
C      ON REMPLIT COORP COMPLETEMENT
      DO 1 J=NPO1,6
         K1 = J - NPO
         K2 = K1 + 1
         IF ( K2 .GT. NPO ) K2 = 1
         COORP(1,J) = 0.5 * ( COORP(1,K1) + COORP(1,K2) )
         COORP(2,J) = 0.5 * ( COORP(2,K1) + COORP(2,K2) )
    1 CONTINUE
C  ----  TRIANGLE P2 DROIT OU COURBE  ----
    2 CONTINUE
      NUMER = 0
      DO 3 J=1,4
         JJ = 3 * ( J - 1 ) + 1
         CALL RANGP1(NUMER,COORP,NUMP2(JJ),B4,XX,YY,SOL)
         NUMER = NUMER + 3
    3 CONTINUE
      END
