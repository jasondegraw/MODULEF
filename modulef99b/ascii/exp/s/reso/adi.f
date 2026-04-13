      SUBROUTINE ADI(NX,NY,KX,KY,HX,HY,TOL,NC,NUMIT,NNX,NNY,IN1,IN2,IN3,
     +           IN4,TR,EF,DT2,V,XM,XL,D,E,EG1,EG2,EG3,EG4,AX1,BX1,CX1,
     +           BX2,AY1,BY1,CY1,BY2,AHX,BHX,CHX,BMM,BVV,CVM,CMM,AMV,B2,
     +           IMPRE,IMPRIM)
C   *******************************************************************
C                  SUBROUTINE ADI
C
C   BUT:  IMPLEMENTATION DE L ALGORITHME DES DIRECTIONS ALTERNEES
C   ---   POUR LE MODULE ADIMFE
C
C   *******************************************************************
C   PROGRAMMEURS: L.D.MARINI - P.PIETRA
C                 IAN-CNR, PAVIA  MARS 1986
C   *******************************************************************
      DOUBLE PRECISION V,XM,XL,D,E,EG1,EG2,EG3,EG4,DD,DXM,EXM,
     +           DXL,EXL,EV
      DIMENSION DT2(*),V(*),XM(*),XL(*),D(*),BHX(*),AHX(*),CHX(*),
     +          E(*),BMM(*),BVV(*),AMV(*),CVM(*),CMM(*),BX1(*),
     +          BY1(*),CX1(*),EF(*),EG1(*),EG2(*),EG3(*),EG4(*),
     +          CY1(*),AX1(*),AY1(*),BX2(*),BY2(*),B2(*)
  101 FORMAT('1',78('&')/' MODULE ADIMFE : IMPRESSION DES',
     +' RESULTATS'/1X,78('&'))
  102 FORMAT(//1X,'   NOEUD',21X,'COORDONNEES',26X,'U',
     +16X,'-A(X,Y)DU/DX',10X,'-A(X,Y)DU/DY'//)
  103 FORMAT(//1X,'CONVERGENCE APRES',I5,'  ITERATIONS.',/1X,
     +'ERREUR FINAL D ITERATION= ',G13.6)
  100 FORMAT(4X,I5,5X,E17.7,5X,E17.7,5X,D17.7,5X,D17.7,5X,D17.7)
C
      ITAU=0
      ICYCLE=1
      EV=0.
      EQ=0.
      DO 5 ISTEP=1,NUMIT
C      IF ( ITAU .EQ. NC ) ICYCLE=ICYCLE+1     OPTIM
      I=(ISTEP-1)/NC
      ITAU=ISTEP-I*NC
      TAU2=1./DT2(ITAU)
C
C      PREMIER PASSAGE : DIRECTION X
C      -----------------------------
      DO 10 J=1,NNY
      IR=(J-1)*NX
      DO 10 I=1,NX
   10 B2(IR+I)=TAU2*BX2(IR+I)
      CALL ADIBLK(BX1,CX1,BMM,CMM,BVV,B2,CVM,NX,AMV,AX1,KX,NNY,IN4,IN2)
      CALL SWEEPX(NX,NY,KX,D,E,V,XM,XL,BMM,BVV,AMV,CVM,CMM,
     +HX,HY,EF,EG2,EG4,B2,NNY,EXM,DXM,IN4,IN2,TR,AX1,BX1,CX1)
C
C      DEUXIEME PASSAGE : DIRECTION Y
C      ------------------------------
      DO 11 J=1,NNX
      IR=(J-1)*NY
      DO 11 I=1,NY
   11 B2(IR+I)=TAU2*BY2(IR+I)
      CALL ADIBLK(BY1,CY1,BMM,CMM,BVV,B2,CVM,NY,AMV,AY1,KY,NNX,IN1,IN3)
      CALL SWEEPY(NX,NY,KX,KY,D,E,V,XM,XL,BMM,BVV,AMV,CVM,CMM,
     +HY,HX,EF,EG1,EG3,B2,NNX,EXL,DXL,EV,IN1,IN3,TR,AY1,BY1,CY1)
C
C      TEST D ARRET
C      ------------
      EV=DSQRT(EV)
      EQ=DSQRT((EXM+EXL)/(DXM+DXL))
      IF(EV.GT.TOL) GO TO 5
      IF(EQ.LE.TOL) GO TO 40
    5 CONTINUE
C
C      CORRECTEUR FINAL
C      ----------------
   40 DO 37 J=1,NY
      IE=(J-1)*KX
      IV=(J-1)*NX
      IR=(NNY-1)*IE/(NY-1)
      DD=BX1(IR+1)*XM(IE+1)+CX1(IR+1)*XM(IE+2)
      D(IE+1)=(-V(IV+1)*6.+TR*DD)*(1-IN4) + EG4(J)
      DD=AX1(IR+KX)*XM(IR+NX)+BX1(IR+KX)*XM(IE+KX)
      D(KX+IE)=(V(NX+IV)*6.+TR*DD)*(1-IN2) + EG2(J)
      DO 37 I=2,NX
      DD=AX1(IR+I)*XM(IR+I-1)+BX1(IR+I)*XM(IE+I)+CX1(IR+I)*XM(IE+I+1)
      D(I+IE)=(V(I-1+IV)-V(I+IV))*6. + TR*DD
   37 CONTINUE
      DO 38 J=1,NY
      IE=(J-1)*KX
      IR=(NNY-1)*IE/(NY-1)
      D(1+IE)=BHX(IR+1)*D(1+IE)
      DO 38 I=2,KX
      D(I+IE)=BHX(IR+I)*(D(I+IE)-AHX(IR+I)*D(I-1+IE))
   38 CONTINUE
      DO 39 J=1,NY
      IE=(J-1)*KX
      IR=(NNY-1)*IE/(NY-1)
      XM(KX+IE)=D(KX+IE)
      DO 39 M=1,NX
      I=KX-M
   39 XM(I+IE)=D(I+IE)-CHX(IR+I)*XM(I+1+IE)
      NUMIT=ISTEP
      DO 2 J=1,NY
      IE=(J-1)*KX
      IV=(J-1)*NX
      DO 1 I=1,NX
      XM(IV+I)=.5*(XM(IE+I)+XM(IE+I+1))
    1 XL(IV+I)=.5*(XL(IV+I)+XL(IV+NX+I))
    2 CONTINUE
      ETOT=EV+EQ
C
C      IMPRESSION DES RESULTATS
C      ------------------------
      IF ( IMPRE .NE. 0 ) THEN
      WRITE(IMPRIM,101)
      WRITE(IMPRIM,103) NUMIT,ETOT
      WRITE(IMPRIM,102)
      IE=1
      Y=.5*HY
      DO 3 J=1,NY
      X=.5*HX
      DO 4 I=1,NX
      WRITE(IMPRIM,100)IE,X,Y,V(IE),XM(IE),XL(IE)
      IE=IE+1
    4 X=X+HX
    3 Y=Y+HY
      END IF
      END
