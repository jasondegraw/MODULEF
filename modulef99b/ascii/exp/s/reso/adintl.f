      SUBROUTINE ADINTL(NX,NY,KX,KY,HX,HY,A,B,NNX,NNY,NC,DT1,TT,TR,IUZ,
     +           IN1,IN2,IN3,IN4,COEF,DT2,V,XM,XL,D,EG1,EG2,EG3,EG4,
     +           AX1,BX1,CX1,BX2,AY1,BY1,CY1,BY2,AHX,BHX,CHX,AHY,BHY,
     +           CHY,V0,XM0,XL0,IMPRIM)
C   *******************************************************************
C                  SUBROUTINE ADINTL
C
C   BUT:  INITIALIZATION DE L ALGORITHME
C   ---   POUR LE MODULE ADIMFE
C
C   *******************************************************************
C   PROGRAMMEURS: L.D.MARINI - P.PIETRA
C                 IAN-CNR, PAVIA  MARS 1986
C   *******************************************************************
      DOUBLE PRECISION V,D,XM,XL,EG1,EG3,EG2,EG4,GG,V0,XM0,XL0,GI
      DIMENSION V(*),D(*),BHX(*),CHX(*),AHX(*),XM(*),XL(*)
      DIMENSION EG1(*),EG2(*),EG3(*),EG4(*),DT2(*),V0(*),XM0(*),XL0(*)
      DIMENSION COEF(*),BX1(*),CX1(*),AX1(*),BY1(*),CY1(*),AY1(*)
      DIMENSION BHY(*),CHY(*),AHY(*),BX2(*),BY2(*)
  100 FORMAT(//1X,'DONNEES EN ENTREE :'/1X,17('-'))
  101 FORMAT(/1X,'DOMAIN   (0,A) X (0,B)',24X,':  A  = ',F11.4,
     +'  B  = ',F11.4)
  102 FORMAT(/1X,'NOMBRE DE SUBDIVISIONS',24X,':  NX = ',I6,5X,
     +'  NY = ',I6)
  103 FORMAT(/1X,'NOMBRE D ELEMENTS',29X,':  NE = ',I6)
  104 FORMAT(/1X,'OPERATEUR ELLIPTIQUE A COEFFICIENTS CONSTANTS')
  105 FORMAT(/1X,'OPERATEUR ELLIPTIQUE A COEFFICIENTS',
     +' CONSTANTS PAR MORCEAUX')
  106 FORMAT(/1X,'ALGORITHME CHOISI',29X,':  DIRECTIONS ALTERNEES DE',
     +' TYPE UZAWA')
  107 FORMAT(/1X,'ALGORITHME CHOISI',29X,':  DIRECTIONS ALTERNEES DE',
     +' TYPE ARROW-HURWITZ')
  108 FORMAT(/1X,'LONGUEUR DU CYCLE',29X,':  NC = ',I6)
      NTE=NX*NY
      KNX=NY*KX
      KNY=NX*KY
      HX=A/NX
      HY=B/NY
C
C      IMPRESSION DES DONNEES EN ENTREE
C      --------------------------------
C
      WRITE(IMPRIM,100)
      WRITE(IMPRIM,101)A,B
      WRITE(IMPRIM,102)NX,NY
      WRITE(IMPRIM,103)NTE
      IF ( NNX .EQ. 1 ) THEN
          WRITE(IMPRIM,104)
      ELSE
           WRITE(IMPRIM,105)
      END IF
C
C      INITIALIZATION DE V
C      -------------------
      DO 20 I=1,NTE
   20 V(I)=V0(I)
      IF ( IUZ .EQ. 0 ) THEN
C
C      INITIALIZATION DE XM ET DE XL (SI IUZ = 0)
C      ------------------------------------------
         DO 21 I=1,KNX
   21    XM(I)=XM0(I)
         DO 22 I=1,KNY
   22    XL(I)=XL0(I)
         TT=1.+1./DT1
         TR=1./(1.+DT1)
         WRITE(IMPRIM,107)
      ELSE
         TT=1.
         TR=0.
         WRITE(IMPRIM,106)
      END IF
      WRITE(IMPRIM,108) NC
C
C      CONSTRUCTION DES PARAMETRES DT2
C      -------------------------------
      IE=0
      AMIN=ABS(COEF(1))
      AMAX=AMIN
      DO 1 J=1,NY
      DO 1 I=1,NX
      IE=IE+1
      CF=ABS(COEF(IE))
      IF(AMIN.GT.CF) AMIN=CF
      IF(AMAX.LT.CF) AMAX=CF
    1 CONTINUE
      ROMIN=3.1415927*3.1415927/TT
      IF ( A .LT. B ) THEN
         AA=B*B
      ELSE
         AA=A*A
      END IF
      ROMIN=AMIN*ROMIN/AA
      IF ( HX .GT. HY ) THEN
         HH = HY*HY
      ELSE
         HH = HX*HX
      END IF
      ROMAX=12.*AMAX/HH
      ROMAX=ROMAX/TT
      ROOT=1./(2.*NC-2.)
      RR=ROMAX/ROMIN
      UU=ROOT*ALOG(RR)
      COEFF=EXP(UU)
      COEFF=1./COEFF
      DT2(1)=1./ROMIN
      COEFF=COEFF*COEFF
      DO 40 I=2,NC
      DT2(I)=COEFF*DT2(I-1)
   40 CONTINUE
C
C     PRISE EN COMPTE DES CONDITIONS AUX LIMITES
C     --------------------------------------------
      X=.5*HX
      DO 11 I=1,NX
      GG=GI(1,X,0.,IN1)
      EG1(I)=(1-IN1)*6.*GG + IN1*GG*COEF(I)
      GG= GI(3,X,B,IN3)
      EG3(I)=(IN3-1)*6.*GG + IN3*GG*COEF(I+NX*(NY-1))
   11 X=X+HX
      Y=.5*HY
      DO 12 I=1,NY
      GG=GI(4,0.,Y,IN4)
      EG4(I)=(1-IN4)*6.*GG + IN4*GG*COEF((I-1)*NX+1)
      GG= GI(2,A,Y,IN2)
      EG2(I)=(IN2-1)*6.*GG + IN2*GG*COEF(I*NX)
   12 Y=Y+HY
C
C      MATRICES DU SYSTEME
C      -------------------
      IE=0
      DO 10 J=1,NY
      DO 10 I=1,NX
      IE=IE+1
   10 COEF(IE)=1./COEF(IE)
      DO 8 J=1,NNY
      IR=(J-1)*KX
      IV=(J-1)*NX
      BX2(IV+1)=HX/COEF(IV+1)
      BX1(IR+1)=2.*TT*HX*COEF(IV+1)*(1-IN4) + IN4
      BX1(IR+KX)=2.*TT*HX*COEF(IV+NX)*(1-IN2) - IN2
      CX1(IR+1)=TT*HX*COEF(IV+1)*(1-IN4)
      CX1(IR+KX)=0.
      AX1(IR+1)=0.
      AX1(IR+KX)=TT*HX*COEF(IV+NX)*(1-IN2)
      DO 9 I=2,NX
      BX1(IR+I)=2.*TT*HX*(COEF(IV+I-1)+COEF(IV+I))
      CX1(IR+I)=TT*HX*COEF(IV+I)
      AX1(IR+I)=TT*HX*COEF(IV+I-1)
      BX2(IV+I)=HX/COEF(IV+I)
    9 CONTINUE
    8 CONTINUE
      DO 18 J=1,NNX
      IR=(J-1)*KY
      IV=(J-1)*NY
      BY2(IV+1)=HY/COEF(J)
      BY1(IR+1)=2.*TT*HY*COEF(J)*(1-IN1) + IN1
      BY1(IR+KY)=2.*TT*HY*COEF(J+NX*(NY-1))*(1-IN3) - IN3
      CY1(IR+1)=TT*HY*COEF(J)*(1-IN1)
      CY1(IR+KY)=0.
      AY1(IR+1)=0.
      AY1(IR+KY)=TT*HY*COEF(J+NX*(NY-1))*(1-IN3)
      DO 19 I=2,NY
      BY1(IR+I)=2.*TT*HY*(COEF(J+(I-2)*NX)+COEF(J+(I-1)*NX))
      CY1(IR+I)=TT*HY*COEF(J+(I-1)*NX)
      AY1(IR+I)=TT*HY*COEF(J+(I-2)*NX)
      BY2(IV+I)=HY/COEF((I-1)*NX+J)
   19 CONTINUE
   18 CONTINUE
      CALL ADIFCT (BX1,CX1,AX1,NNY,NX,AHX,BHX,CHX)
      IF(IUZ.NE.1) RETURN
C
C      CALCUL DE XM ET XL INITIAUX (SI IUZ=1)
C      --------------------------------------
      DO  2 J=1,NY
      IE=(J-1)*KX
      IV=(J-1)*NX
      D(IE+1)=-V(IV+1)*6.*(1-IN4) +EG4(J)
      D(IE+KX)=V(IV+NX)*6.*(1-IN2) +EG2(J)
      DO  2 I=2,NX
    2 D(IE+I)=6.*(V(IV+I-1)-V(IV+I))
C
      DO  3 J=1,NY
      IE=(J-1)*KX
      IR=(NNY-1)*IE/(NY-1)
      D(IE+1)=BHX(IR+1)*D(IE+1)
      DO  3 I=2,KX
    3 D(IE+I)=BHX(IR+I)*(D(IE+I)-AHX(IR+I)*D(IE+I-1))
C
      DO  4 J=1,NY
      IE=(J-1)*KX
      IR=(NNY-1)*IE/(NY-1)
      XM(IE+KX)=D(IE+KX)
      DO  4 II=1,NX
      I=KX-II
    4 XM(IE+I)=D(IE+I)-CHX(IR+I)*XM(IE+I+1)
C
      CALL ADIFCT(BY1,CY1,AY1,NNX,NY,AHY,BHY,CHY)
C
C
      DO  5 I=1,NX
      D(I)=-V(I)*6.*(1-IN1) +EG1(I)
      D(I+NX*NY)=V(I+NX*(NY-1))*6.*(1-IN3) + EG3(I)
      DO  5 J=2,NY
    5 D(I+(J-1)*NX)=6.*(V(I+(J-2)*NX)-V(I+(J-1)*NX))
C
      DO  6 I=1,NX
      IR=(NNX-1)*(I-1)*KY/(NX-1)
      D(I)=BHY(IR+1)*D(I)
      DO  6 J=2,KY
    6 D(I+(J-1)*NX)=BHY(IR+J)*(D(I+(J-1)*NX)-AHY(IR+J)*D(I+(J-2)*NX))
C
      DO  7 I=1,NX
      IR=(NNX-1)*(I-1)*KY/(NX-1)
      XL(I+NX*NY)=D(I+NX*NY)
      DO  7 JJ=1,NY
      J=KY-JJ
    7 XL(I+(J-1)*NX)=D(I+(J-1)*NX)-CHY(IR+J)*XL(I+J*NX)
      END
