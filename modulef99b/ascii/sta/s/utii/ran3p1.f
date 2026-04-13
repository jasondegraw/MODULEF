      SUBROUTINE RAN3P1(NUMER,COORP,INDIC,B4,XX,YY,ZZ,SOL)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                          S.P RAN3P1
C                          ----------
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
      DIMENSION COORP(3,*),B4(*),XX(*),YY(*),ZZ(*),SOL(*),INDIC(*)
      DO 3 J=1,3
         JJ = J + NUMER
         XX(JJ)   = COORP(1, INDIC(J) )
         YY(JJ)   = COORP(2, INDIC(J) )
         ZZ(JJ)   = COORP(3, INDIC(J) )
         SOL(JJ)  = B4( INDIC(J) )
    3 CONTINUE
      END
