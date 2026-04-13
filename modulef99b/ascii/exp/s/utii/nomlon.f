      SUBROUTINE NOMLON(N,N1,L,L1)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                   UTILITAIRE NOMLON
C                   *****************
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C ----------------------------------------------------------------------
C BUT :
C ---
C       SI N = 0 ALORS NOMLON AFFECTE A N LES 4 CARACTERES DE N1
C                SINON N EST INCHANGE
C       L EST LA LONGUEUR MAXIMUM DE L ET DE L1
C ----------------------------------------------------------------------
      CHARACTER*4 N1
      IF(N.EQ.0) N=ICHAR4(N1)
      L=MAX0(L,L1)
      END
