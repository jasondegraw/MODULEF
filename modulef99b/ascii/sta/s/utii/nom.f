      SUBROUTINE NOM(N,N1)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :      SI N = 0 ALORS NOM AFFECTE A N LES 4 CARACTERES DE N1
C  ---        SINON N EST INCHANGE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*4 N1
      IF(N.EQ.0) N=ICHAR4(N1)
      END
