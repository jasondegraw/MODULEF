      SUBROUTINE AZEROD(I1,I2,I3,A)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : INITIALISATION A ZERO D UN TABLEAU A AYANT I1 * I2 * I3
C ---   VARIABLES DOUBLE PRECISION
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN 189 ET INRIA FEVRIER 1980
C ......................................................................
      DOUBLE PRECISION A
      DIMENSION A(*)
      L = I1 * I2 * I3
            DO 1 I = 1 , L
            A(I) = 0.D0
    1       CONTINUE
      END
