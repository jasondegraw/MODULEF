      SUBROUTINE ATAD(I1,I2,A,TA)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                    S.P. ATAD
C                    ---------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : TRANSPOSER LA MATRICE A(I1,I2) DANS LA MATRICE TA(I2,I1)
C ......................................................................
      DOUBLE PRECISION A,TA
      DIMENSION A(I1,I2),TA(I2,I1)
C
            DO 1 I=1,I1
                 DO 2 J=1,I2
                 TA(J,I) = A(I,J)
    2            CONTINUE
    1       CONTINUE
      END
