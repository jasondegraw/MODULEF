      SUBROUTINE MBMIXT(ENU)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT   : CALCUL DE LA MATRICE B(V,FI)-C(V,LAMDA)
C         POUR L'ELEMENT MIXT HHJ1
C PARAMETRES D'ENTREE
C ENU   : COEFFICIENT DE POISSON
C PARAMETRES RESULTATS
C B     : TABLEAU RESULTATS  (B(3,6)).
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR: D.MARINI, LAN-CNR,PAVIA ET IRIA, JANVIER 1980
C ....................................................................
      DOUBLE PRECISION BT,BN,VET,DL1,TX1,TY1,XN1,YN1,DL2,
     +TX2,TY2,XN2,YN2,DL3,TX3,TY3,XN3,YN3,C,ENU,
     +ENU1,B,A1,A2
      DIMENSION BT(3,3)
      COMMON/THELA0/I1,I2,I3,I4,VET(5),DL1,TX1,TY1,XN1,YN1,
     +DL2,TX2,TY2,XN2,YN2,DL3,TX3,TY3,XN3,YN3,
     +IS1,IS2,IS3,IS4,B(3,6),N(940)
C     CALCOLO DI B(V,FI) SENZA MOLTIPLICAZIONE PER D
      BT(1,1)=-1.
      BT(1,2)=0.
      BT(1,3)=1.
      BT(2,1)=1.
      BT(2,2)=-1.
      BT(2,3)=0.
      BT(3,1)=0.
      BT(3,2)=1.
      BT(3,3)=-1.
      ENU1=1.-ENU
      DO 2 I=1,3
      A1=BT(I,1)*(TX1*YN1+TY1*XN1)+BT(I,2)*(TX2*YN2+TY2*XN2)
     ++BT(I,3)*(TX3*YN3+TY3*XN3)
      B(2,I)=ENU1*A1
    2 CONTINUE
      DO 3 I=1,3
      A1=BT(I,1)*TY1*YN1+BT(I,2)*TY2*YN2+BT(I,3)*TY3*YN3
      B(3,I)=ENU1*A1
      A1=BT(I,1)*TX1*XN1+BT(I,2)*TX2*XN2+BT(I,3)*TX3*XN3
      B(1,I)=ENU1*A1
    3 CONTINUE
C    CALCOLO C(V,L) SENZA MOLTIPLICAZIONE PER D
      B(1,4)=DL1*(XN1*XN1+ENU*YN1*YN1)*IS1
      B(1,5)=DL2*(XN2*XN2+ENU*YN2*YN2)*IS2
      B(1,6)=DL3*(XN3*XN3+ENU*YN3*YN3)*IS3
      B(2,4)=2.*DL1*XN1*YN1*ENU1*IS1
      B(2,5)=2.*DL2*XN2*YN2*ENU1*IS2
      B(2,6)=2.*DL3*XN3*YN3*ENU1*IS3
      B(3,4)=DL1*(ENU*XN1*XN1+YN1*YN1)*IS1
      B(3,5)=DL2*(ENU*XN2*XN2+YN2*YN2)*IS2
      B(3,6)=DL3*(ENU*XN3*XN3+YN3*YN3)*IS3
      END
