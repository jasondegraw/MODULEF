      SUBROUTINE COJACO(J21,ITRI,X,Y,AJAI,VAR,NSU)
C ----------------------------------------------------------------------
C PROGRAMMEUR : CONCA
C               DSTEER  INRIA
C ----------------------------------------------------------------------
C
C     CALCULE DU JACOBIEN ASSOCIE AU TRIANGLE NT
C
C
       DOUBLE PRECISION AJAI(2,2,*),VAR(2,*),XIK,XJK,YIK,YJK,DET,AUX,
     +DETA,SUR2
       DIMENSION J21(*),ITRI(6,*),NSU(6,*)
       DIMENSION X(*),Y(*)
      COMMON/NSC002/NSTP,NSTU,NSTU2,NELEM,NSIU,NSFU,NSIP,NSFP
      COMMON/NSC004/NBTRID,NBTRIC,NBQUAD,NBQUAC,NBTRIR,NBQUAR
      COMMON/NSC007/NTRI,NQUA
C
      IF (NBTRID.EQ.0) GO TO 100
      DO 20 NT=1,NBTRID
      NI=ITRI(1,NT)
      NSU(1,NT)=2*NI-1
      NI=J21(NI)
      NJ=ITRI(2,NT)
      NSU(2,NT)=2*NJ-1
      NJ=J21(NJ)
      NK=ITRI(3,NT)
      NSU(3,NT)=2*NK-1
      NK=J21(NK)
      DO 10 K=4,6
      NSU(K,NT)=2*ITRI(K,NT)-1
   10 CONTINUE
      X31=X(NK)-X(NI)
      Y31=Y(NK)-Y(NI)
      X21=X(NJ)-X(NI)
      Y21=Y(NJ)-Y(NI)
      DET=X21*Y31-X31*Y21
      AUX=1./DET
      AJAI(1,1,NT)= AUX*Y31
      AJAI(1,2,NT)=-AUX*Y21
      AJAI(2,1,NT)=-AUX*X31
      AJAI(2,2,NT)= AUX*X21
      SUR2=DET
      DETA=DET/6.0
      IF(SUR2.LE.0.) SUR2=-SUR2
      IF(DETA.LE.0.) DETA=-DETA
      VAR(1,NT)=DETA
      VAR(2,NT)=SUR2
   20 CONTINUE
C
C     TRIANGLES COURBES
C
  100 CONTINUE
      IF (NBTRIC.EQ.0) GO TO 200
      NT1=NBTRID+1
      DO 40 NT=NT1,NTRI
      NI=ITRI(1,NT)
      NSU(1,NT)=2*NI-1
C      NI=J21(NI)
      NJ=ITRI(2,NT)
      NSU(2,NT)=2*NJ-1
C      NJ=J21(NJ)
      NK=ITRI(3,NT)
      NSU(3,NT)=2*NK-1
C      NK=J21(NK)
      DO 30 K=4,6
      NSU(K,NT)=2*ITRI(K,NT)-1
   30 CONTINUE
   40 CONTINUE
C
  200 CONTINUE
      END
