      DOUBLE PRECISION FUNCTION DPDOT(N,SY,INDEX,SX)
      INTEGER N,INDEX(*),I
      DOUBLE PRECISION SY(*),SX(*)
      DOUBLE PRECISION X
      IF (N .EQ. 0) THEN
         DPDOT = 0.
         RETURN
      ENDIF
      X = 0
      DO 10 I=1,N
        X = X + SY(INDEX(I))*SX(I)
10    CONTINUE
      DPDOT = X
      END
