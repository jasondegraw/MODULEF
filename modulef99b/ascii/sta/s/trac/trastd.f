      SUBROUTINE TRASTD
C ======================================================================
C BUT : DEFINIRE LES CONDITIONS STANDARD DE LA VISU
C ======================================================================
C PROGRAMMEURS :PL.GEORGE A.GOLGOLAB INRIA MAI 1988
C ======================================================================
C
      INTEGER PILE
C     COMMONS DE TRACE :
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XMIO(10),XMAO(10),
     &                      YMIO(10),YMAO(10),ZMIO(10),ZMAO(10)
      COMMON/ COMTRG /IOPTVU(10,5),OBS(10,5,3),PVU(10,5,3),
     &                ALPHA(10,5),BETA(10,5),ANGVI(10,5),ANGEL(10,5),
     &                IVERTI(10,5),DMIN(10,5),DMAX(10,5)
      COMMON/ COMTRM /XMIM(10,5),XMAM(10,5),YMIM(10,5),YMAM(10,5),
     &                PILE(10),IDEP
      COMMON/ COMTGZ /IEZOOM,CUBE(2,3),PVUZOO(3),ALFZOO,BETZOO
C
C
      PI = 3.1415926
      PILE(NUMBER) = PILE(NUMBER) + 1
      IF ( PILE(NUMBER) .GE. 6 ) THEN
         PILE(NUMBER) = 1
      END IF
C     --- CONDITION D'OBSERVATION :
      IFEN = 1
      CALL FENTR2(XMIF(IFEN),XMAF(IFEN),YMIF(IFEN),YMAF(IFEN))
      IMA = PILE(NUMBER)
C     ---   DONNEES : ANGLES ==> CALCUL POBS ET PVU
      ANGVI(NUMBER,IMA) = PI * 30. / 180.
      ANGEL(NUMBER,IMA) = PI * 30. / 180.
      ALPHA(NUMBER,IMA) = PI * 10. / 180.
C
      CUBE(1,1) = XMIO(NUMBER)
      CUBE(1,2) = YMIO(NUMBER)
      CUBE(1,3) = ZMIO(NUMBER)
      CUBE(2,1) = XMAO(NUMBER)
      CUBE(2,2) = YMAO(NUMBER)
      CUBE(2,3) = ZMAO(NUMBER)
      VISEE = ANGVI(NUMBER,IMA)
      ELEVA = ANGEL(NUMBER,IMA)
      ALFA  = ALPHA(NUMBER,IMA)
      CALL DEOBPV(CUBE,VISEE,ELEVA,ALFA,BET,IVERT)
      BETA(NUMBER,IMA) = BET
      IOPTVU(NUMBER,IMA)=1
      END
