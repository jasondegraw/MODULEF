      SUBROUTINE SLOPE(PE,PT,C,R,IRES)
      REAL PT(2),C(2),R,PE(3)
      INTEGER IRES
C
C     RENVOIE PE = PENTE D'UNE DROITE PASSANT PAR PT , 
C     TANGENTE A UN CERCLE (C,R)
C
      REAL V1,V2

      V1=C(1)-PT(1)
      V2=C(2)-PT(2)
      PE(2)=V1*V1+V2*V2-R*R
      IF (ABS(PE(2))-1.E-6.LT.0) THEN
        GOTO 40
      ELSEIF(ABS(PE(2))-1.E-6.EQ.0) THEN
        GOTO 40
      ELSE
        GOTO 10
      ENDIF
10    PE(2)=SQRT(ABS(PE(2)))
      PE(1)=R*V1-PE(2)*V2
      PE(2)=R*V2+PE(2)*V1
      IF (PE(2).LT.0) THEN
        GOTO 30
      ELSEIF(PE(2).EQ.0) THEN
        GOTO 30
      ELSE
        GOTO 20
      ENDIF
20    PE(1)=-PE(1)
      PE(2)=-PE(2)
      IRES=-1
      GOTO 50
30    IRES=0
      GOTO 50
40    IRES=1
50    CONTINUE
      END
