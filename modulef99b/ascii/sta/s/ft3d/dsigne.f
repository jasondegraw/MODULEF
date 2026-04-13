      INTEGER FUNCTION DSIGNE(X)
      DOUBLE PRECISION X
C     RENVOIE 1 SI X>0
C             0 SI X=0
C            -1 SI X <0

      IF (X.LT.0.D0) THEN
        DSIGNE=-1
      ELSEIF(X.EQ.0.D0) THEN
        DSIGNE=0
      ELSE
        DSIGNE=1
      ENDIF
      END
