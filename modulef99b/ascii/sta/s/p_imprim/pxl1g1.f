      SUBROUTINE PXL1G1(X1,Y1,X2,Y2,FRABUF,NX,NY,ICAR)
      INTEGER X1,Y1,X2,Y2
      CHARACTER FRABUF(NY)*132,ICAR
      REAL L1,L2,DX,DY,X,Y,EPS
      DATA EPS /1.E-3/
C
      L1=ABS(X2-X1)
      L2=ABS(Y2-Y1)
      IF(L1.EQ.0..AND.L2.EQ.0.)THEN
        FRABUF(Y1)(X1:X1)=ICAR
        RETURN
      ENDIF
      L1=MAX(L1,L2)
      IF(L1.LT.1.)THEN
        FRABUF(Y1)(X1:X1)=ICAR
        RETURN
      ENDIF
      DX=FLOAT(X2-X1)/L1
      DY=FLOAT(Y2-Y1)/L1
      X=X1+.5
      Y=Y1+.5
      IMAX=IFIX(L1)+1
      DO 200 I=1,IMAX
        IX=IFIX(X)
        IY=IFIX(Y)
        FRABUF(IY)(IX:IX)=ICAR
        X=X+DX
        Y=Y+DY
200   CONTINUE
      RETURN
      END
