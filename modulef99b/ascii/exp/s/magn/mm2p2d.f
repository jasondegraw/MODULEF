      SUBROUTINE MM2P2D(X1,X2,X3,Y1,Y2,Y3,AE,NDSDE,CARMIL)
      DOUBLE PRECISION AK3,X21,Y21,X31,Y31,CARMIL,DELTA,AM
      DIMENSION AE(78),CARMIL(5,*),AM(21)
C
      AK3=CARMIL(NDSDE,3)
      X21=X2-X1
      Y21=Y2-Y1
      X31=X3-X1
      Y31=Y3-Y1
      DELTA=DABS(X21*Y31-X31*Y21)/2.D0
      AM(1)=6.D0
      AM(2)=-1.D0
      AM(3)=6.D0
      AM(4)=-1.D0
      AM(5)=-1.D0
      AM(6)=6.D0
      AM(7)=0.D0
      AM(8)=0.D0
      AM(9)=-4.D0
      AM(10)=32.D0
      AM(11)=-4.D0
      AM(12)=0.D0
      AM(13)=0.D0
      AM(14)=16.D0
      AM(15)=32.D0
      AM(16)=0.D0
      AM(17)=-4.D0
      AM(18)=0.D0
      AM(19)=16.D0
      AM(20)=16.D0
      AM(21)=32.D0
C
      DO 3 I=1,21
      AM(I)=AM(I)/180.D0
    3 CONTINUE
      DO 1 I=1,78
      AE(I)=0.D0
    1 CONTINUE
C
      AE(1)=AK3*AM(1)
      AE(3)=AM(1)
      AE(4)=AK3*AM(2)
      AE(6)=AK3*AM(3)
      AE(8)=AM(2)
      AE(10)=AM(3)
      AE(11)=AK3*AM(4)
      AE(13)=AK3*AM(5)
      AE(15)=AK3*AM(6)
      AE(17)=AM(4)
      AE(19)=AM(5)
      AE(21)=AM(6)
      AE(22)=AK3*AM(7)
      AE(24)=AK3*AM(8)
      AE(26)=AK3*AM(9)
      AE(28)=AK3*AM(10)
      AE(30)=AM(7)
      AE(32)=AM(8)
      AE(34)=AM(9)
      AE(36)=AM(10)
      AE(37)=AK3*AM(11)
      AE(39)=AK3*AM(12)
      AE(41)=AK3*AM(13)
      AE(43)=AK3*AM(14)
      AE(45)=AK3*AM(15)
      AE(47)=AM(11)
      AE(49)=AM(12)
      AE(51)=AM(13)
      AE(53)=AM(14)
      AE(55)=AM(15)
      AE(56)=AK3*AM(16)
      AE(58)=AK3*AM(17)
      AE(60)=AK3*AM(18)
      AE(62)=AK3*AM(19)
      AE(64)=AK3*AM(20)
      AE(66)=AK3*AM(21)
      AE(68)=AM(16)
      AE(70)=AM(17)
      AE(72)=AM(18)
      AE(74)=AM(19)
      AE(76)=AM(20)
      AE(78)=AM(21)
C
      DO 2 I=1,78
      AE(I)=AE(I)*DELTA
    2 CONTINUE
      END
