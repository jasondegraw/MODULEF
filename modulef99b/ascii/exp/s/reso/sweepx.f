      SUBROUTINE SWEEPX(NX,NY,KX,D,E,V,XM,XL,BMM,BVV,AMV,CVM,CMM,
     +HX,HY,EF,EG2,EG4,B2,NNY,EXM,DXM,IN4,IN2,TR,A1,B1,C1)
C   *******************************************************************
C                  SUBROUTINE SWEEPX
C
C   BUT:  PREMIER PASSAGE : DIRECTION X
C   ---   POUR LE MODULE ADIMFE
C
C   *******************************************************************
C   PROGRAMMEURS: L.D.MARINI - P.PIETRA
C                 IAN-CNR, PAVIA  MARS 1986
C   *******************************************************************
      DOUBLE PRECISION V,XM,XL,D,E,EG2,EG4,DD,XX,VXM,DXM,EXM
      DIMENSION D(*),E(*),V(*),XM(*),XL(*),BMM(*),B2(*),
     + BVV(*),AMV(*),CVM(*),CMM(*),EF(*),EG2(*),EG4(*),A1(*),B1(*),C1(*)
C
      DO 7 J=1,NY
      IE=(J-1)*KX
      IV=(J-1)*NX
      IR=(NNY-1)*IE/(NY-1)
      IRV=(NNY-1)*IV/(NY-1)
      DD=B1(IR+1)*XM(IE+1)+C1(IR+1)*XM(IE+2)
      D(1+IE)=EG4(J) + (1-IN4)* TR*DD
      DD=A1(IR+KX)*XM(IE+NX)+B1(IR+KX)*XM(IE+KX)
      D(KX+IE)=EG2(J) +(1-IN2)* TR*DD
      E(1+IV)=B2(IRV+1)*V(1+IV)+(-XL(1+IV+NX)+XL(1+IV))*HX/HY+EF(1+IV)*
     +        HX
      DO 7 I=2,NX
      DD=A1(IR+I)*XM(IE+I-1)+B1(IR+I)*XM(IE+I)+C1(IR+I)*XM(IE+I+1)
      D(I+IE)=TR*DD
      E(I+IV)=B2(IRV+I)*V(I+IV)+(-XL(I+IV+NX)+XL(I+IV))*HX/HY+EF(I+IV)
     +          *HX
    7 CONTINUE
C
      DO 11 J=1,NY
      IE=(J-1)*KX
      IV=(J-1)*NX
      IR=(NNY-1)*IE/(NY-1)
      IRV=(NNY-1)*IV/(NY-1)
      D(1+IE)=BMM(IR+1)*D(1+IE)
      E(1+IV)=BVV(IRV+1)*(E(1+IV)+D(1+IE))
      DO 10 I=2,NX
      D(I+IE)=BMM(IR+I)*(D(I+IE)-A1(IR+I)*D(I-1+IE)-AMV(IR+I)*E(I-1+IV))
   10 E(I+IV)=BVV(IRV+I)*(E(I+IV)+D(I+IE))
      DD=D(KX+IE)-A1(IR+KX)*D(NX+IE)-E(NX+IV)*AMV(IR+KX)
   11 D(KX+IE)=BMM(IR+KX)*DD
C
C        BACKWARD SOLUTION
C
      EXM=0.
      DXM=0.
      NNN=NX-1
      DO 12 J=1,NY
      IE=(J-1)*KX
      IV=(J-1)*NX
      IR=(NNY-1)*IE/(NY-1)
      VXM=XM(IE+KX)
      XM(KX+IE)=D(KX+IE)
       XX=XM(IE+KX)
       EXM=EXM+(VXM-XX)*(VXM-XX)
      DXM=DXM+XX*XX
      DO 13 M=1,NNN
      I=KX-M
      VXM=XM(I+IE)
      V(I+IV)=E(I+IV)-CVM(IR+I)*XM(I+1+IE)
      XM(I+IE)=D(I+IE)-6.*BMM(IR+I)*V(I+IV)-CMM(IR+I)*XM(I+1+IE)
      XX=XM(IE+I)
      EXM=EXM+(VXM-XX)*(VXM-XX)
      DXM=DXM+XX*XX
   13 CONTINUE
      VXM=XM(1+IE)
      V(1+IV)=E(1+IV)-CVM(IR+1)*XM(2+IE)
      XX=D(1+IE)-6.*BMM(IR+1)*V(1+IV)-CMM(IR+1)*XM(2+IE)
      XM(1+IE)=IN4 *D(1+IE) + (1-IN4)*XX
      XX=XM(IE+1)
      EXM=EXM+(VXM-XX)*(VXM-XX)
      DXM=DXM+XX*XX
   12 CONTINUE
       END
