      REAL FUNCTION SPDOT(N,SY,INDEX,SX)
      INTEGER N,INDEX(1:N),I
      REAL SY(*),SX(N)
      DOUBLE PRECISION X
      X = 0
      DO 10 I=1,N
        X = X + SY(INDEX(I))*SX(I)
10    CONTINUE
      SPDOT = X
      END
