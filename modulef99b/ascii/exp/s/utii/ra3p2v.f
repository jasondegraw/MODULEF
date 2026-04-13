      SUBROUTINE RA3P2V(NPO,COORP,B4,XX,YY,ZZ,SOL,NDIM)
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
C  PROGRAMMEUR  : PL GEORGE  ( A.GOLGOLAB )   INRIA  JUILLET 1987
C  ....................................................................
C
      DIMENSION COORP(NDIM,*),B4(3,*),XX(*),YY(*),ZZ(*)
     +         ,SOL(3,*)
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
         DO 1 I = 1 , NDIM
           COORP(I,J) = 0.5 * ( COORP(I,K1) + COORP(I,K2) )
    1 CONTINUE
C  ----  TRIANGLE P2 DROIT OU COURBE  ----
    2 CONTINUE
      NUMER = 0
      DO 3 J=1,4
         JJ = 3 * ( J - 1 ) + 1
         CALL RA3P1V(NUMER,COORP,NUMP2(JJ),B4,XX,YY,ZZ,SOL,NDIM)
         NUMER = NUMER + 3
    3 CONTINUE
      END
