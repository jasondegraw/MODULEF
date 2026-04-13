      SUBROUTINE DIROPT(U,W,F,RO,C,IBU1,IBU2,JBU,AJAI,VAR,
     +NSU,ADIU,LBAU,J21,ITRI,IQUA,X,Y,UA,SI)
C ----------------------------------------------------------------------
C PROGRAMMEUR : CONCA
C               DSTEER  INRIA
C ----------------------------------------------------------------------
C
C     CALCUL DU RO OPTIMAL
C
C     EN ENTREE :
C
C               U       CONTIENT  U(M)
C               W       CONTIENT  W(M)
C               F       CONTIENT LE SECOND MEMBRE CONSTANT AU COURS
C                       DES INTERATIONS GRADIENT-CONJUGUE
C               C       CONTIENT J( U )   ( C'EST-@-DIRE POUR
C                                           LAMDA = 0  )
C               LES PARAMETRES HABITUELS...
C
C     EN SORTIE :
C               RO      CONTIENT  LAMBDA   OPTIMUM
C
C     VECTEURS DE TRAVAIL :
C               UA       DESTINE @ CONTENIR   U - LAMDAESSAI * W
C               SI
C
C
C
C
C ----------------------------------------------------------------------
C
      DOUBLE PRECISION ROMIN(3),FMIN(3),U(*),W(*),F(*),
     +RO,C,ECM,XRO,RAUX,SN,SD,S,PR,
     +VAR(2,*),AJAI(2,2,*),ADIU(*),UA(*),SI(*)
      DIMENSION JBU(*),NSU(6,*),LBAU(*),IBU1(*),IBU2(*)
     +,X(*),Y(*),ITRI(6,*),IQUA(8,*),J21(*)
      COMMON/NSC002/NSTP,NSTU,NSTU2,NTRI,NSIU,NSFU,NSIP,NSFP
C
C
      ECM=C
      XRO=1.D-08
  240 CONTINUE
      ROMIN(1)=RO*0.5
      ROMIN(2)=RO
      ROMIN(3)=RO*2.
      L=0
  300 L=L+1
      RAUX=ROMIN(L)
      DO 10 I=1,NSTU2
      UA(I)=U(I)-RAUX*W(I)
   10 CONTINUE
      CALL DIETAT(UA,F,SI,UA,FMIN(L),IBU1,IBU2,JBU,ADIU,LBAU,
     + AJAI,VAR,NSU,J21,ITRI,IQUA,X,Y)
      IF(L.NE.2) GO TO 352
      IF(FMIN(1).LT.FMIN(2)) GO TO 380
      GO TO 355
  352 CONTINUE
      IF(L.NE.1) GO TO 355
      IF(FMIN(1).LT.ECM) GO TO 355
      RO=RO*0.5
C
C     TEST D'ARRET
C
      IF(RO.LT.XRO) GO TO 500
C
      GO TO 240
  355 CONTINUE
      IF(L.LT.3) GO TO 300
  360 IF(FMIN(1).LT.FMIN(2)) GO TO 380
  370 IF(FMIN(2)-FMIN(3)) 450,450,420
  380 ROMIN(3)=ROMIN(2)
      FMIN(3)=FMIN(2)
      ROMIN(2)=ROMIN(1)
      FMIN(2)=FMIN(1)
      ROMIN(1)=ROMIN(1)*0.5
      RAUX=ROMIN(1)
      DO 20 I=1,NSTU2
      UA(I)=U(I)-RAUX*W(I)
   20 CONTINUE
      CALL DIETAT(UA,F,SI,UA,FMIN(1),IBU1,IBU2,JBU,ADIU,LBAU,
     + AJAI,VAR,NSU,J21,ITRI,IQUA,X,Y)
      GO TO 360
  420 CONTINUE
  425 ROMIN(1)=ROMIN(2)
      FMIN(1)=FMIN(2)
      ROMIN(2)=ROMIN(3)
      FMIN(2)=FMIN(3)
      ROMIN(3)=ROMIN(3)*2.
      RAUX=ROMIN(3)
      DO 30 I=1,NSTU2
      UA(I)=U(I)-RAUX*W(I)
   30 CONTINUE
      CALL DIETAT(UA,F,SI,UA,FMIN(3),IBU1,IBU2,JBU,ADIU,LBAU,
     + AJAI,VAR,NSU,J21,ITRI,IQUA,X,Y)
      GO TO 370
  450 RO=ROMIN(2)
      IF(FMIN(2).EQ.FMIN(3)) GO TO 500
  451 CONTINUE
C
C     CALCUL DE RO INTERPOLE
C
      SN=0.
      SD=0.
      DO 454 I=1,3,1
      S=0.
      PR=1.
      DO 452 J=1,3
      IF(I.EQ.J) GO TO 452
      S=S+ROMIN(J)
      PR=PR*(ROMIN(I)-ROMIN(J))
  452 CONTINUE
      SN=SN+FMIN(I)*S/PR
  454 SD=SD+FMIN(I)/PR
      RO=SN/SD/2.
  460 CONTINUE
  468 CONTINUE
  500 CONTINUE
      END
