      SUBROUTINE AZEROC(I1,I2,I3,A)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : INITIALISATION A ZERO D UN TABLEAU A AYANT I1 * I2 * I3
C ---   VARIABLES COMPLEXE SIMPLE PRECISION 
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : TECHSONIC           TEL : 93 74 66 58
C ......................................................................
      COMPLEX A
      DIMENSION A(*)
      L = I1 * I2 * I3
            DO 1 I = 1 , L
            A(I) = CMPLX(0,0)
    1       CONTINUE
      END
