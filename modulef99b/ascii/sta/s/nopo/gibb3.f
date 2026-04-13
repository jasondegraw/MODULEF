      SUBROUTINE GIBB3(M,NOE,SND1,SND2,IVOIS,MUNE,ILV,ILV1,ILV2
     +,NDEG,IWK,NPER,NDLS,IDFLT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TROUVER LES 2 EXTREMITES SND1 ET SND2 DU PSEUDO-DIAMETRE AVEC
C  ---   LEURS ST DE NIVEAUX RESPECTIVES LVL1 ET LVL2.
C  ...................................................................
      INTEGER SND,SND1,TT,SND2
      DIMENSION M(*),IVOIS(*),MUNE(*),NDEG(*),ILV(*),ILV1(*),ILV2(*),
     +          IWK(*),NPER(*),NDLS(*)
      COMMON/GIBBCC/ IDPTH,IDEG,XC
      FLAG = 0
      MTW2 = NOE
      SND = SND1
   10 DO 20 I=1,NOE
         ILV(I) = 0
   20 CONTINUE
      LVLN = 1
      CALL GIBB4(SND,IVOIS,MUNE,ILV,IWK,LVLWTH,LVLBOT
     +,LVLN,MAXLW,MTW2)
      IF(FLAG.GE.1) GO TO 50
      FLAG = 1
   30 IDPTH = LVLN-1
      MTW1 = MAXLW
      DO 40 I=1,NOE
         ILV1(I) = ILV(I)
   40 CONTINUE
      NDXN = 1
      NDXL = 0
      MTW2 = NOE
      TT = LVLBOT+LVLWTH-1
      DO 100 I=LVLBOT,TT
         J = I-LVLBOT+1
         NPER(J) =  IWK(I)
  100 CONTINUE
      CALL GIBB5(NDLS,NPER,NDXL,LVLWTH,NDEG)
      SND = NDLS(1)
      GO TO 10
   50 IF(IDPTH.GE.LVLN-1)GO TO 60
      SND1 = SND
      GO TO 30
   60 IF(MAXLW.GE.MTW2) GO TO80
      MTW2 = MAXLW
      SND2 = SND
      DO 70 I=1,NOE
         ILV2(I) = ILV(I)
   70 CONTINUE
   80 IF(NDXN.EQ.NDXL) GO TO 90
      NDXN = NDXN+1
      SND = NDLS(NDXN)
      GO TO 10
   90 IDFLT = 1
      IF(MTW2.LE.MTW1) IDFLT = 2
      END
