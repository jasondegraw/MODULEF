      SUBROUTINE AZEROR(I1,I2,I3,A)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                      S.P. AZEROR
C                      -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : INITIALISATION A ZERO D UN TABLEAU A AYANT I1 * I2 * I3
C ----- VARIABLES REELLES SIMPLE PRECISION
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN 189 ET INRIA FEVRIER 1980
C ......................................................................
      DIMENSION A(*)
C
      L = I1 * I2 * I3
            DO 1 I = 1 , L
            A(I) = 0.
    1       CONTINUE
      END
