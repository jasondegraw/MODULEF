      SUBROUTINE BMAT(ENU)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT  : CALCUL DU TERME B(V,FI) POUR L'ELEMENT ASHE H31D
C
C  PARAMETRES D'ENTREE
C    ENU  : COEFFICIENT DE POISSON
C  PARAMETRES RESULTATS
C    B    : TABLEAU RESULTATS (DOUBLE PRECISION- B(9,9) DANS
C           LE COMMON/THELA0/)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR: D.MARINI, LAN-CNR, PAVIA ET IRIA, JANVIER 1980
C ....................................................................
      DOUBLE PRECISION B,ENU,ENU1,CT1,CT2,CT3,CN1,
     +CN2,CN3,CF1,CF2,CF3,C1,C2,CT,CN,CF,
     + A11,A12,A21,A22,DET,C3,
     +DL1,TX1,TY1,XN1,YN1,DL2,TX2,TY2,XN2,YN2,DL3,TX3,
     +TY3,XN3,YN3,C,A,F
      DIMENSION B1(10),CT(9,3),CF(9,3),CN(9,3)
      COMMON/THELA0/I1,I2,I3,I4,A11,A12,A21,A22,DET,DL1,TX1,
     +TY1,XN1,YN1,DL2,TX2,TY2,XN2,YN2,DL3,TX3,TY3,XN3,YN3,
     +C(3,2),B(9,9),A(45),N(716)
      DATA B1/-0.5,-0.08333333,0.5,0.08333333,0.5,
     +0.08333333,0.5,-0.08333333,0.16666666,0.33333333/
      ENU1=1.-ENU
      CT1=TX1*XN1*ENU1
      CT2=TX2*XN2*ENU1
      CT3=TX3*XN3*ENU1
      CT(1,1)=0.
      CT(1,2)=CT2
      CT(1,3)=CT3
      CT(2,1)=CT1
      CT(2,2)=0.
      CT(2,3)=CT3
      CT(3,1)=CT1
      CT(3,2)=CT2
      CT(3,3)=0.
      CN1=DL1*(ENU1*XN1*XN1+ENU)
      CN2=DL2*(ENU1*XN2*XN2+ENU)
      CN3=DL3*(ENU1*XN3*XN3+ENU)
      CN(1,1)=0.
      CN(1,2)=CN2
      CN(1,3)=CN3
      CN(2,1)=CN1
      CN(2,2)=0.
      CN(2,3)=CN3
      CN(3,1)=CN1
      CN(3,2)=CN2
      CN(3,3)=0.
      DO 1 J=1,3
      CF1=DL1*(XN1*C(J,1)+ENU*YN1*C(J,2))
      CF2=DL2*(XN2*C(J,1)+ENU*YN2*C(J,2))
      CF3=DL3*(XN3*C(J,1)+ENU*YN3*C(J,2))
      CF(J,1)=CF1
      CF(J,2)=CF2
      CF(J,3)=CF3
    1 CONTINUE
      CT1=ENU1*(TX1*YN1+TY1*XN1)
      CT2=ENU1*(TX2*YN2+TY2*XN2)
      CT3=ENU1*(TX3*YN3+TY3*XN3)
      CT(4,1)=0.
      CT(4,2)=CT2
      CT(4,3)=CT3
      CT(5,1)=CT1
      CT(5,2)=0.
      CT(5,3)=CT3
      CT(6,1)=CT1
      CT(6,2)=CT2
      CT(6,3)=0.
      CN1=DL1*2.*ENU1*XN1*YN1
      CN2=DL2*2.*ENU1*XN2*YN2
      CN3=DL3*2.*ENU1*XN3*YN3
      CN(4,1)=0.
      CN(4,2)=CN2
      CN(4,3)=CN3
      CN(5,1)=CN1
      CN(5,2)=0.
      CN(5,3)=CN3
      CN(6,1)=CN1
      CN(6,2)=CN2
      CN(6,3)=0.
      DO 2 J=1,3
      CF1=DL1*ENU1*(YN1*C(J,1)+XN1*C(J,2))
      CF2=DL2*ENU1*(YN2*C(J,1)+XN2*C(J,2))
      CF3=DL3*ENU1*(YN3*C(J,1)+XN3*C(J,2))
      CF(J+3,1)=CF1
      CF(J+3,2)=CF2
      CF(J+3,3)=CF3
    2 CONTINUE
      CT1=ENU1*TY1*YN1
      CT2=ENU1*TY2*YN2
      CT3=ENU1*TY3*YN3
      CT(7,1)=0.
      CT(7,2)=CT2
      CT(7,3)=CT3
      CT(8,1)=CT1
      CT(8,2)=0.
      CT(8,3)=CT3
      CT(9,1)=CT1
      CT(9,2)=CT2
      CT(9,3)=0.
      CN1=DL1*(ENU1*YN1*YN1+ENU)
      CN2=DL2*(ENU1*YN2*YN2+ENU)
      CN3=DL3*(ENU1*YN3*YN3+ENU)
      CN(7,1)=0.
      CN(7,2)=CN2
      CN(7,3)=CN3
      CN(8,1)=CN1
      CN(8,2)=0.
      CN(8,3)=CN3
      CN(9,1)=CN1
      CN(9,2)=CN2
      CN(9,3)=0.
      DO 3 J=1,3
      CF1=DL1*(ENU*XN1*C(J,1)+YN1*C(J,2))
      CF2=DL2*(ENU*XN2*C(J,1)+YN2*C(J,2))
      CF3=DL3*(ENU*XN3*C(J,1)+YN3*C(J,2))
      CF(J+6,1)=CF1
      CF(J+6,2)=CF2
      CF(J+6,3)=CF3
    3 CONTINUE
      DO 4 J=1,7,3
      B(J,1)=-CF(J,1)*B1(5)+CT(J,3)*B1(3)-CF(J,3)*B1(7)
      C1=CT(J,3)*B1(4)+CF(J,3)*B1(8)
      C2=CF(J,1)*B1(6)
      C3=CN(J,3)*B1(9)
      B(J,2)=-C2*TX1*DL1-C1*TX3*DL3+C3*XN3
      B(J,3)=-C2*TY1*DL1-C1*TY3*DL3+C3*YN3
      B(J,4)=-CF(J,1)*B1(7)-CF(J,2)*B1(5)+CT(J,2)*B1(1)
      C2=CF(J,1)*B1(8)
      C1=CT(J,2)*B1(2)-CF(J,2)*B1(6)
      C3=CN(J,2)*B1(9)
      B(J,5)=-C2*TX1*DL1+C1*TX2*DL2+C3*XN2
      B(J,6)=-C2*TY1*DL1+C1*TY2*DL2+C3*YN2
      B(J,7)=CT(J,2)*B1(3)-CF(J,2)*B1(7)+
     +CT(J,3)*B1(1)-CF(J,3)*B1(5)
      C1=CT(J,2)*B1(4)-CF(J,2)*B1(8)
      C2=CT(J,3)*B1(2)+CF(J,3)*B1(6)
      B(J,8)=C1*TX2*DL2+CN(J,2)*B1(10)*XN2-
     +C2*TX3*DL3+CN(J,3)*B1(10)*XN3
      B(J,9)=C1*TY2*DL2+CN(J,2)*B1(10)*YN2-
     +C2*TY3*DL3+CN(J,3)*B1(10)*YN3
      B(J+1,1)=CT(J+1,1)*B1(1)-CF(J+1,1)*B1(5)+
     +CT(J+1,3)*B1(3)-CF(J+1,3)*B1(7)
      C1=CT(J+1,1)*B1(2)+CF(J+1,1)*B1(6)
      C2=CT(J+1,3)*B1(4)-CF(J+1,3)*B1(8)
      B(J+1,2)=-C1*TX1*DL1+CN(J+1,1)*B1(10)*XN1+
     +C2*TX3*DL3+CN(J+1,3)*B1(10)*XN3
      B(J+1,3)=-C1*TY1*DL1+CN(J+1,1)*B1(10)*YN1+
     +C2*TY3*DL3+CN(J+1,3)*B1(10)*YN3
      B(J+1,4)=CT(J+1,1)*B1(3)-CF(J+1,1)*B1(7)-CF(J+1,2)*B1(5)
      C1=CT(J+1,1)*B1(4)+CF(J+1,1)*B1(8)
      C2=CN(J+1,1)*B1(9)
      C3=CF(J+1,2)*B1(6)
      B(J+1,5)=-C1*TX1*DL1+C2*XN1-C3*TX2*DL2
      B(J+1,6)=-C1*TY1*DL1+C2*YN1-C3*TY2*DL2
      B(J+1,7)=CT(J+1,3)*B1(1)-CF(J+1,3)*B1(5)-CF(J+1,2)*B1(7)
      C2=CF(J+1,2)*B1(8)
      C1=CT(J+1,3)*B1(2)-CF(J+1,3)*B1(6)
      C3=CN(J+1,3)*B1(9)
      B(J+1,8)=-C2*TX2*DL2+C1*TX3*DL3+C3*XN3
      B(J+1,9)=-C2*TY2*DL2+C1*TY3*DL3+C3*YN3
      B(J+2,1)=CT(J+2,1)*B1(1)-CF(J+2,1)*B1(5)-CF(J+2,3)*B1(7)
      C1=CT(J+2,1)*B1(2)-CF(J+2,1)*B1(6)
      C2=CN(J+2,1)*B1(9)
      C3=CF(J+2,3)*B1(8)
      B(J+2,2)=C1*TX1*DL1+C2*XN1-C3*TX3*DL3
      B(J+2,3)=C1*TY1*DL1+C2*YN1-C3*TY3*DL3
      B(J+2,4)=CT(J+2,1)*B1(3)-CF(J+2,1)*B1(7)+
     +CT(J+2,2)*B1(1)-CF(J+2,2)*B1(5)
      C1=CT(J+2,1)*B1(4)-CF(J+2,1)*B1(8)
      C2=CT(J+2,2)*B1(2)+CF(J+2,2)*B1(6)
      C3=B1(10)*(CN(J+2,1)*XN1+CN(J+2,2)*XN2)
      B(J+2,5)=C1*TX1*DL1+C3-C2*TX2*DL2
      C3=B1(10)*(CN(J+2,1)*YN1+CN(J+2,2)*YN2)
      B(J+2,6)=C1*TY1*DL1+C3-C2*TY2*DL2
      B(J+2,7)=CT(J+2,2)*B1(3)-CF(J+2,2)*B1(7)-CF(J+2,3)*B1(5)
      C1=CT(J+2,2)*B1(4)+CF(J+2,2)*B1(8)
      C2=CN(J+2,2)*B1(9)
      C3=CF(J+2,3)*B1(6)
      B(J+2,8)=-C1*TX2*DL2+C2*XN2-C3*TX3*DL3
      B(J+2,9)=-C1*TY2*DL2+C2*YN2-C3*TY3*DL3
    4 CONTINUE
      END
