      SUBROUTINE ITD1D2(P,D1,D2,IRES)
C ----------------------------------------------------------------------
      REAL P(2),D1(3),D2(3)
      INTEGER IRES
C
C     POINT INTERSECTION DE DEUX DROITES
C
      P(2)=D1(2)*D2(1)-D1(1)*D2(2)
      IF (ABS(P(2)) .GT. 1.E-7) THEN
        P(1)=(D2(2)*D1(3)-D1(2)*D2(3))/P(2)
        P(2)=(D1(1)*D2(3)-D2(1)*D1(3))/P(2)
        IRES=0
      ELSE
        IRES=1
      ENDIF
      END
