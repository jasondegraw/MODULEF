      SUBROUTINE PJP1D1(P,P1,D1)
C ----------------------------------------------------------------------
      REAL P(2),D1(3),P1(2)
C
C     POINT PROJECTION DE P1 SUR LA DROITE D1
C
       REAL X,Y,Z,T
       X=D1(2)*D1(2)*P1(1)
       Y=D1(1)*D1(2)*P1(2)
       Z=D1(1)*D1(3)
       T=(D1(1)*D1(1))+(D1(2)*D1(2))
       P(1)=(X-Y-Z)/T
       X=D1(1)*D1(1)*P1(2)
       Y=D1(1)*D1(2)*P1(1)
       Z=D1(2)*D1(3)
       P(2)=(X-Y-Z)/T
      END
