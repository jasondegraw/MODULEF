      SUBROUTINE DP1P2(D,P1,P2,IRES)
C ----------------------------------------------------------------------
      REAL D(3),P1(2),P2(2)
      INTEGER IRES
C
C     DROITE PASSANT PAR DEUX POINTS P1 ET P2
C
      REAL R
      
      D(1)=P1(2)-P2(2)
      D(2)=P2(1)-P1(1)
      R=SQRT(D(1)**2+D(2)**2)
      IF(R.NE.0.)THEN
        D(1)=D(1)/R
        D(2)=D(2)/R
        D(3)=-(D(1)*P1(1)+D(2)*P1(2))
        IRES=0
      ELSE
        D(1)=0.
        D(2)=0.
        D(3)=0.
        IRES=1
      ENDIF
      END
