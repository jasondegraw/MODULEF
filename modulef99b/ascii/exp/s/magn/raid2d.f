      SUBROUTINE MR2P2D(X1,X2,X3,Y1,Y2,Y3,AE,NDSDE,CARMIL)
      DOUBLE PRECISION X21,Y21,X31,Y31,DELTA,AK1,AK2,AK4,
     +CARMIL,AH,DELTA2,X,Y,B1,B2,B3,C1,C2,C3,G1,G2,G3,G4,
     +AES
      DIMENSION AE(78),CARMIL(5,*),AH(3,3),X(3,6),Y(3,6),
     +G1(21),G2(21),G3(6,6),G4(6,6),IP(12),AES(78)
      DATA IP/1,7,2,8,3,9,4,10,5,11,6,12/
C
      AK1=CARMIL(NDSDE,1)
      AK2=CARMIL(NDSDE,2)
      AK4=CARMIL(NDSDE,4)
      X21=X2-X1
      Y21=Y2-Y1
      X31=X3-X1
      Y31=Y3-Y1
      DELTA=DABS(X21*Y31-X31*Y21)/2.D0
      DELTA2=2.*DELTA
      B1=Y2-Y3
      B2=Y31
      B3=-Y21
      C1=X3-X2
      C2=-X31
      C3=X21
C
      X(1,1)=3.D0*B1
      X(1,2)=-B2
      X(1,3)=-B3
      X(1,4)=4.D0*B2
      X(1,5)=0.D0
      X(1,6)=4.D0*B3
      X(2,1)=-B1
      X(2,2)=3.D0*B2
      X(2,3)=-B3
      X(2,4)=4.D0*B1
      X(2,5)=4.D0*B3
      X(2,6)=0.D0
      X(3,1)=-B1
      X(3,2)=-B2
      X(3,3)=3.D0*B3
      X(3,4)=0.D0
      X(3,5)=4.D0*B2
      X(3,6)=4.D0*B1
      Y(1,1)=3.D0*C1
      Y(1,2)=-C2
      Y(1,3)=-C3
      Y(1,4)=4.D0*C2
      Y(1,5)=0.D0
      Y(1,6)=4.D0*C3
      Y(2,1)=-C1
      Y(2,2)=3.D0*C2
      Y(2,3)=-C3
      Y(2,4)=4.D0*C1
      Y(2,5)=4.D0*C3
      Y(2,6)=0.D0
      Y(3,1)=-C1
      Y(3,2)=-C2
      Y(3,3)=3.D0*C3
      Y(3,4)=0.D0
      Y(3,5)=4.D0*C2
      Y(3,6)=4.D0*C1
C
      DO 10 I=1,3
      DO 10 J=1,6
      X(I,J)=X(I,J)/DELTA2
      Y(I,J)=Y(I,J)/DELTA2
   10 CONTINUE
C
      AH(1,1)=2.D0
      AH(1,2)=1.D0
      AH(1,3)=1.D0
      AH(2,1)=1.D0
      AH(2,2)=2.D0
      AH(2,3)=1.D0
      AH(3,1)=1.D0
      AH(3,2)=1.D0
      AH(3,3)=2.D0
C
      DO 1 I=1,3
      DO 1 J=1,3
      AH(I,J)=AH(I,J)/12.D0
    1 CONTINUE
C
      CALL TABA2D(6,3,X,AH,G1)
      CALL TABA2D(6,3,Y,AH,G2)
C
      DO 2 I=1,21
      G1(I)=DELTA*(G1(I)+G2(I))
    2 CONTINUE
C
      CALL TABCND(6,3,X,AH,Y,G3)
      CALL TABCND(6,3,Y,AH,X,G4)
C
      DO 3 I=1,6
      DO 3 J=1,6
      G3(I,J)=AK4*DELTA*(G3(I,J)-G4(I,J))
    3 CONTINUE
      DO 4 I=1,21
      G2(I)=AK2*G1(I)
      G1(I)=AK1*G1(I)
    4 CONTINUE
C
      N1=21
      N2=6
      DO 5 I=1,N1
      AES(I)=G1(I)
    5 CONTINUE
C
      N=0
      DO 6 J=1,N2
      JJ=J
      DO 6 I=1,J
      N=N+1
      N3=N1+JJ*N2+N
      AES(N3)=G2(N)
    6 CONTINUE
C
      N5=0
      N=0
      DO 7 J=1,N2
      N4=J-1
      N5=N5+N4
      DO 7 I=1,N2
      N=N+1
      N3=N1+N+N5
      AES(N3)=G3(I,J)
    7 CONTINUE
C
      N=0
      N6=2*N2
      DO 8 J=1,N6
      DO 8 I=1,J
      N=N+1
      L1=IP(I)
      L2=IP(J)
      IF(L1.LE.L2) GO TO 9
      L3=L1
      L1=L2
      L2=L3
    9 CONTINUE
      L3=((L2-1)*L2)/2+L1
      AE(N)=AES(L3)
    8 CONTINUE
      END
