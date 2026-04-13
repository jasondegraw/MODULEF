      SUBROUTINE ALEAD(IC,N,A)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                      S.P. ALEAD
C                      ----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT:CALCUL DE NOMBRES ALEATOIRES DE LA FORME : X=MOD(A*X+C,M)
C     M=2**E+P
C     IP=-1,0,+1
C     IC PREMIER AVEC M
C     IA-1 MULTIPLE DES NOMBRES PREMIERS DIVISANT M
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : D.BEGIS IRIA  VERSAILLES    JANVIER 1979
C ......................................................................
      DOUBLE PRECISION A(*)
C
      IE=15
      M=2**IE
      IA=2**8+1
      IX=2**7-29
            DO 1 I=1,N
            IX=IX*IA+IC
            IX=MOD(IX,M)
            A(I)=IX * 1.D-6
    1       CONTINUE
      END
