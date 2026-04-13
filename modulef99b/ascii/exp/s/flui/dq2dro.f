      SUBROUTINE DQ2DRO (C,F,NPI,A,DX,DY,DJ)
C --------------------------------------------------------
C  PROGRAMMEUR : F HECHT INRIA 1985
C ----------------------------------------------------------------------
      IMPLICIT DOUBLE PRECISION (A-H,O-Z)
      DIMENSION C(2,*),A(8,*),F(31,NPI),DX(9,NPI),DY(9,NPI),DJ(NPI)
C
C      F(X,Y)=A+BX+CY+DXY
C
      A1=C(1,1)
      A2=C(2,1)
      B1=C(1,2)-C(1,1)
      B2=C(2,2)-C(2,1)
      C1=C(1,4)-C(1,1)
      C2=C(2,4)-C(2,1)
      D1=C(1,1)+C(1,3)-C(1,2)-C(1,4)
      D2=C(2,1)+C(2,3)-C(2,2)-C(2,4)
      ALPHA=0
      DO 10 I=1,4
       DO 10 J=1,8
   10   A(J,I)=0.
      DO 100 IP=1,NPI
       X=F(1,IP)
       Y=F(2,IP)
       BETA=F(3,IP)
       XFB=BETA*(A1+X*(B1+D1*Y)+C1*Y)
       YFB=BETA*(A2+X*(B2+D2*Y)+C2*Y)
       DX1=B1+D1*Y
       DX2=B2+D2*Y
       DY1=C1+D1*X
       DY2=C2+D2*X
       DJ(IP)=DX1*DY2-DX2*DY1
       DO 50 I=1,8
        XI=F(I+13,IP)
        YI=F(I+22,IP)
        DI1= XI*DY2-YI*DX2
        DI2=-XI*DY1+YI*DX1
        DX(I,IP)=DI1
        DY(I,IP)=DI2
C                                     XDX
        A(I,1)=A(I,1)+XFB*DI1
C                                     XDY
        A(I,2)=A(I,2)+XFB*DI2
C                                     YDX
        A(I,3)=A(I,3)+YFB*DI1
C                                     YDY
        A(I,4)=A(I,4)+YFB*DI2
   50  CONTINUE
       X9=F(22,IP)
       Y9=F(31,IP)
       DX(9,IP)= X9*DY2-Y9*DX2
       DY(9,IP)=-X9*DY1+Y9*DX1
       ALPHA=ALPHA+XFB*DX(9,IP)
  100 CONTINUE
      ALPHA1=-1/ALPHA
      DO 110 I=1,4
       DO 110 J=1,8
  110   A(J,I)=A(J,I)*ALPHA1
      END
