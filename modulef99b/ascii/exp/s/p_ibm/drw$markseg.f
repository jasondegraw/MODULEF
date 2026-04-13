      SUBROUTINE DRW$MARKSEG(X0,Y0,ALPHA,SLENGTH,FACT)
      FF= 1.0
      PI=4.*ATAN(1.)
      AL=ALPHA*PI/180.
      T = FACT*FF*SLENGTH/20.
      IF(T.LT.0.028) T = .028
      R = FF*SLENGTH/2.
      TX=T*SIN(AL)
      TY=T*COS(AL)
      RX=R*COS(AL)
      RY=R*SIN(AL)
      X1=RX+TX
      Y1=RY-TY
      X2=RX-TX
      Y2=RY+TY
         CALL GSMOVE(X0+X1,Y0+Y1)
         CALL GSPAT(16)
         CALL GSAREA(0)
         CALL GSLINE(X0+X2,Y0+Y2)
         CALL GSLINE(X0-X1,Y0-Y1)
         CALL GSLINE(X0-X2,Y0-Y2)
         CALL GSLINE(X0+X1,Y0+Y1)
         CALL GSENDA
      END
