      SUBROUTINE MIMAXI(ITAB,LTAB,IMIN,IMAX)
C ======================================================================
C BUT : CALCULER LE MIN ET LE MAX DU TABLEAU ENTIER ITAB
C ======================================================================
C ENTREE :
C     ITAB : LE TABLEAU EN QUESTION
C     LTAB : LONGUEUR DU TABLEAU
C SORTIE :
C     IMIN & IMAX
C ======================================================================
C     A.GOLGOLAB  INRIA JUILLET 1988
C ======================================================================
C
      DIMENSION ITAB(LTAB)
C
      IMIN = ITAB(1)
      IMAX = ITAB(1)
C
      DO 1 I = 2 , LTAB
         IMIN = MIN(IMIN,ITAB(I))
         IMAX = MAX(IMAX,ITAB(I))
    1 CONTINUE
C
      END
