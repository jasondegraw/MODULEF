      INTEGER FUNCTION ISIGNE(I)
      INTEGER I
C     RENVOIE 1 SI I>0
C             0 SI I=0
C            -1 SI I <0

      IF (I.LT.0) THEN
        ISIGNE=-1
      ELSEIF(I.EQ.0) THEN
        ISIGNE=0
      ELSE
        ISIGNE=1
      ENDIF
      END
