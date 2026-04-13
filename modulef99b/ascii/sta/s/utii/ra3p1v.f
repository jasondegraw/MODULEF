      SUBROUTINE RA3P1V(NUMER,COORP,INDIC,B4,XX,YY,ZZ,SOL,NDIM)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRAITER UN TRIANGLE P1
C  ---
C  PARAMETRES D ENTREE :
C  -------------------
C  NUMER   : NUMERO DU PREMIER POINT
C  COORP   : COORDONNEES DES POINTS
C  INDIC   : INDICAGE DANS COORP ET B4
C  B4      : TABLEAU DES SOLUTIONS AUX 3 POINTS
C  PARAMETRES DE SORTIE :
C  ---------------------
C  XX      : ABCISSES DES POINTS P1
C  YY      : LEURS ORDONNEES
C  SOL     : SOLUTIONS DES POINTS P1
C  ....................................................................
C  PROGRAMMEUR  : PL GEORGE  ( A.GOLGOLAB )  INRIA  JUILLET 1987
C  ....................................................................
C
      DIMENSION COORP(NDIM,*),B4(3,*),XX(*),YY(*),ZZ(*),SOL(3,*)
     +          ,INDIC(*)
      DO 3 J=1,3
         JJ = J + NUMER
         XX(JJ)   = COORP(1, INDIC(J) )
         YY(JJ)   = COORP(2, INDIC(J) )
         IF (NDIM .EQ. 3) ZZ(JJ)   = COORP(3, INDIC(J) )
         DO 1 I = 1 , NDIM
            SOL(I,JJ)  = B4( I , INDIC(J) )
    1    CONTINUE
    3 CONTINUE
      END
