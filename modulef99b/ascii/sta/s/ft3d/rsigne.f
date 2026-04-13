      INTEGER FUNCTION RSIGNE(X)
      REAL X
C     RENVOIE 1 SI X>0
C             0 SI X=0
C            -1 SI X <0

      IF (X.LT.0.) THEN
        RSIGNE=-1
      ELSEIF(X.EQ.0.) THEN
        RSIGNE=0
      ELSE
        RSIGNE=1
      ENDIF
      END
