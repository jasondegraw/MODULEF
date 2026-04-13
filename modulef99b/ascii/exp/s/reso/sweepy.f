      SUBROUTINE SWEEPY(NX,NY,KX,KY,D,E,V,XM,XL,BMM,BVV,AMV,CVM,CMM,
     +HY,HX,EF,EG1,EG3,B2,NNX,EXL,DXL,EV,IN1,IN3,TR,A1,B1,C1)
C   *******************************************************************
C                  SUBROUTINE SWEEPY
C
C   BUT:  DEUXIEM PASSAGE : DIRECTION Y
C   ---   POUR LE MODULE ADIMFE
C
C   *******************************************************************
C   PROGRAMMEURS: L.D.MARINI - P.PIETRA
C                 IAN-CNR, PAVIA  MARS 1986
C   *******************************************************************
      DOUBLE PRECISION V,XM,XL,D,E,EG1,EG3,DD,XX,VXL,DXL,EXL,VV,DV,EV
      DIMENSION D(*),E(*),V(*),XM(*),XL(*),BMM(*),B2(*),
     + BVV(*),AMV(*),CVM(*),CMM(*),EF(*),EG1(*),EG3(*),A1(*),B1(*),C1(*)
C
      DO 14 I=1,NX
      IR=(NNX-1)*(I-1)*KY/(NX-1)
      IRV=(NNX-1)*(I-1)*NY/(NX-1)
      DD=B1(IR+1)*XL(I)+C1(IR+1)*XL(I+NX)
      D(I)=EG1(I) + (1-IN1)*TR*DD
      DD=A1(IR+KY)*XL(NX*NY+I-NX)+B1(IR+KY)*XL(NX*NY+I)
      D(I+NX*NY)=EG3(I) + (1-IN3)*TR*DD
      E(I)=B2(IRV+1)*V(I)+(XM(I)-XM(I+1))*HY/HX+EF(I)*HY
      DO 14 J=2,NY
      IE=(J-1)*KX
      IV=(J-1)*NX
      DD=A1(IR+J)*XL(IV+I-NX)+B1(IR+J)*XL(IV+I)+C1(IR+J)*XL(IV+I+NX)
      D(I+IV)=TR*DD
   14 E(I+IV)=B2(IRV+J)*V(I+IV)+(XM(I+IE)-XM(I+1+IE))*HY/HX+EF(I+IV)*HY
      DO 18 I=1,NX
      IR=(NNX-1)*(I-1)*KY/(NX-1)
      IRV=(NNX-1)*(I-1)*NY/(NX-1)
      D(I)=BMM(IR+1)*D(I)
      E(I)=BVV(IRV+1)*(E(I)+D(I))
      DO 17 J=2,NY
      IE=(J-1)*NX
      DD=D(I+IE)-A1(IR+J)*D(I+IE-NX)-E(I+IE-NX)*AMV(IR+J)
      D(I+IE)=DD*BMM(IR+J)
   17 E(I+IE)=BVV(IRV+J)*(E(I+IE)+D(I+IE))
      IE=NX*NY
      D(I+IE)=D(I+IE)-A1(IR+KY)*D(I+IE-NX)-E(I+IE-NX)*AMV(IR+KY)
   18 D(I+IE)=BMM(IR+KY)*D(I+IE)
      EXL=0.
      EV=0.
      DXL=0.
      DV=0.
      NNN=NY-1
      DO 19 I=1,NX
      IR=(NNX-1)*(I-1)*KY/(NX-1)
      VXL=XL(I+NX*NY)
      XL(I+NX*NY)=D(I+NX*NY)
      XX=XL(I+NX*NY)
      EXL=EXL+(VXL-XX)*(VXL-XX)
      DXL=DXL+XX*XX
      DO 20 M=1,NNN
      J=KY-M
      IE=(J-1)*NX
      VV=V(I+IE)
      VXL=XL(I+IE)
      V(I+IE)=E(I+IE)-CVM(IR+J)*XL(I+IE+NX)
      XL(I+IE)=D(I+IE)-6.*BMM(IR+J)*V(I+IE)-CMM(IR+J)*XL(I+IE+NX)
      XX=XL(I+IE)
      EXL=EXL+(VXL-XX)*(VXL-XX)
      DXL=DXL+XX*XX
      EV=EV+(VV-V(I+IE))*(VV-V(I+IE))
      DV=DV+V(I+IE)*V(I+IE)
   20 CONTINUE
      VV=V(I)
      VXL=XL(I)
      V(I)=E(I)-CVM(IR+1)*XL(I+NX)
      XX=D(I)-6.*BMM(IR+1)*V(I)-CMM(IR+1)*XL(I+NX)
      XL(I)=(1-IN1)*XX + IN1*D(I)
      XX=XL(I)
      EXL=EXL+(VXL-XX)*(VXL-XX)
      DXL=DXL+XX*XX
      EV=EV+(VV-V(I))*(VV-V(I))
      DV=DV+V(I)*V(I)
   19 CONTINUE
      EV=EV/DV
      END
