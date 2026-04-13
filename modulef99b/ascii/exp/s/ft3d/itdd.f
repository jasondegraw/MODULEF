      SUBROUTINE ITDD(P,D1,D2,IRES)
      REAL P(2),D1(3),D2(3)
      INTEGER IRES
C
C     RENVOIE P= POINT INTERSECTION DES DEUX DROITES D1 ET D2
C             IRES = 0 SI OK
C
      P(2)=D1(2)*D2(1)-D1(1)*D2(2)
      IF (ABS(P(2))-1.E-6.LT.0) THEN
        GOTO 20
      ELSEIF(ABS(P(2))-1.E-6.EQ.0) THEN
        GOTO 20
      ELSE
        GOTO 10
      ENDIF
10    P(1)=(D2(2)*D1(3)-D1(2)*D2(3))/P(2)
      P(2)=(D1(1)*D2(3)-D2(1)*D1(3))/P(2)
      IRES=0
      GOTO 30
20    IRES=1
30    CONTINUE
      END
