      SUBROUTINE JA1UQ2(Q1,U,X,Y,U1,IOP)
C --------------------------------------------------------
C  PROGRAMMEUR : F HECHT INRIA 1985
C ----------------------------------------------------------------------
      IMPLICIT DOUBLE PRECISION (A-H,O-Z)
      DIMENSION Q1(2,*),U(2,*),U1(*)
      X21=2.D0*X-1.D0
      X1 =1.D0-X
      Y21=2.D0*Y-1.D0
      Y1 =1.D0-Y
      DX1 = -        X1*X21
      DX2 =  4.D0 *  X *X1
      DX3 =          X *X21
      DY1 = -        Y1*Y21
      DY2 =  4.D0 *  Y *Y1
      DY3 =          Y *Y21
      W1=DX1*DY1
      W2=DX3*DY1
      W3=DX3*DY3
      W4=DX1*DY3
      W5=DX2*DY1
      W6=DX3*DY2
      W7=DX2*DY3
      W8=DX1*DY2
      W9=DX2*DY2
        V1=W1*U(1,1)+W2*U(1,2)+W3*U(1,3)+W4*U(1,4)+W5*U(1,5)
     +    +W6*U(1,6)+W7*U(1,7)+W8*U(1,8)+W9*U(1,9)
        V2=W1*U(2,1)+W2*U(2,2)+W3*U(2,3)+W4*U(2,4)+W5*U(2,5)
     +    +W6*U(2,6)+W7*U(2,7)+W8*U(2,8)+W9*U(2,9)
C       PRINT,'VITESSE',V1,V2
      IF(IOP.EQ.0) THEN
       DX1=Q1(1,2)+Q1(1,4)*Y
       DX2=Q1(2,2)+Q1(2,4)*Y
       DY1=Q1(1,3)+Q1(1,4)*X
       DY2=Q1(2,3)+Q1(2,4)*X
       DJ=DX1*DY2-DX2*DY1
       U1(1)=( V1*DY2-V2*DY1  ) / DJ
       U1(2)=(-V1*DX2+V2*DX1  ) / DJ
C       PRINT,U1
      ELSE
       U1(1)=V1
       U1(2)=V2
      END IF
      END
