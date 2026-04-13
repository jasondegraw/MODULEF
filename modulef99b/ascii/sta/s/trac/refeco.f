      SUBROUTINE REFECO(TEXT)
C ======================================================================
C BUT : ECHO POUR REFEXX: MESSAGE D'1 LIGNE FENETRE GRAPHIQUE 2
C ======================================================================
C     A.GOLGOLAB     INRIA JUIN 1988
C ======================================================================
      CHARACTER*(*) TEXT
C
      CALL EFFFEG(2)
      CALL PRTEXT(2,TEXT)
      CALL INIMSQ(1)
      END
