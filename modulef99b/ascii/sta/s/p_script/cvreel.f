      CHARACTER*13 FUNCTION CVREEL (X,L)
      REAL X
      INTEGER L
 
      CHARACTER*13 K
      INTEGER I1,I2
 
      K=' '
      IF(ABS(X).LE.1.) THEN
        WRITE (K,'(F12.3)') X
      ELSE
        WRITE (K,'(4PG12.4)') X
      ENDIF
      I1 = 1
10     CONTINUE
      IF(K(I1:I1).EQ.' ') THEN
        I1 = I1 + 1
        GOTO 10
      ENDIF
      I2 = LEN(K)
20    CONTINUE
      IF(K(I2:I2).EQ.' '.OR.K(I2:I2).EQ.'0') THEN
       I2 = I2 - 1
       GOTO 20
      ENDIF
      IF(K(I1:I2).EQ.'.') THEN
        CVREEL = '0.'
        L=3
      ELSE
       CVREEL = K(I1:I2)
       L = I2 - I1 + 2
      ENDIF
      END
