      SUBROUTINE AZEROI(I1,I2,I3,A)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : INITIALISATION A ZERO D UN TABLEAU A AYANT I1 * I2 * I3
C ----- VARIABLES ENTIERES
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN 189 ET INRIA 01/84
C ......................................................................
      INTEGER A(*)
C
      L = I1 * I2 * I3
            DO 1 I = 1 , L
            A(I) = 0
    1       CONTINUE
      END
