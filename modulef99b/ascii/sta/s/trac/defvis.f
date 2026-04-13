      SUBROUTINE DEFVIS(OBSS,PVUU,IVERT,ALPHA,BETA)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  DEFINIR LES CONDITIONS DE VISUALISATION ( CHARGER LE COMMON
C  ---    COMTRG )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE INRIA 1986
C  ...................................................................
      REAL OBSS(3),PVUU(3)
      INTEGER PILE
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XXX(60)
      COMMON/ COMTRM /YYY(200),PILE(10),IDEP
      COMMON/ COMTRG /IOPTVU(10,5),OBS(10,5,3),PVU(10,5,3),
     +                ALFA(10,5),BET(10,5),ANGVI(10,5),ANGEL(10,5),
     +                IVERTI(10,5),DMIN(10,5),DMAX(10,5)
C
      IMA = PILE(NUMBER)
      OBS(NUMBER,IMA,1) = OBSS(1)
      OBS(NUMBER,IMA,2) = OBSS(2)
      OBS(NUMBER,IMA,3) = OBSS(3)
      PVU(NUMBER,IMA,1) = PVUU(1)
      PVU(NUMBER,IMA,2) = PVUU(2)
      PVU(NUMBER,IMA,3) = PVUU(3)
      BETA = ALPHA
      ALFA(NUMBER,IMA) = ALPHA
      BET (NUMBER,IMA) = BETA
      END
