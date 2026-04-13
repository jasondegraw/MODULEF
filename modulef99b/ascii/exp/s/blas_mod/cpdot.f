      COMPLEX FUNCTION CPDOT(N,SY,INDEX,SX)
      INTEGER N,INDEX(*),I
      COMPLEX SY(*),SX(*)
      COMPLEX X
      IF (N .EQ. 0) THEN
         CPDOT = (0.,0.)
         RETURN
      ENDIF
      X = (0.,0.)
      DO 10 I=1,N
        X = X + SY(INDEX(I))*SX(I)
10    CONTINUE
      CPDOT = X
      END
