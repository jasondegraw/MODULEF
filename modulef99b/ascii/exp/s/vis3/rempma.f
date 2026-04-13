      SUBROUTINE REMPMA(INIT,IPAS)
C **********************************************************************
C     BUT : REMPLISSAGE DES MASQUES
C     -----
C            INIT : INITIALISATION
C            IPAS : CHANGEMENT DE MASQUE
C **********************************************************************
C    B. MULLER INRIA 88
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER PILE
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XMIO(10),XMAO(10),
     +                      YMIO(10),YMAO(10),ZMIO(10),ZMAO(10)
      COMMON/ COMVRA /XMIV(10,5),XMAV(10,5),YMIV(10,5),YMAV(10,5)
      COMMON/ COMTRM /XMIM(10,5),XMAM(10,5),YMIM(10,5),YMAM(10,5),
     +                PILE(10),IDEP
      IF ( INIT .EQ. - 1 ) THEN
C          REMPLISSAGE AUTOMATIQUE DE LA PILE DES MASQUES REELLES
        DO 25 KK=1,5
          XMIV(NUMBER,KK)=XMIO(NUMBER)
          XMAV(NUMBER,KK)=XMAO(NUMBER)
          YMIV(NUMBER,KK)=YMIO(NUMBER)
          YMAV(NUMBER,KK)=YMAO(NUMBER)
          PILE(NUMBER) = 1
   25   CONTINUE
      ELSE IF (IPAS .EQ. 3) THEN
        NUMMA = PILE(NUMBER)
        XMIV(NUMBER,NUMMA) = XMIO(NUMBER)
        XMAV(NUMBER,NUMMA) = XMAO(NUMBER)
        YMIV(NUMBER,NUMMA) = YMIO(NUMBER)
        YMAV(NUMBER,NUMMA) = YMAO(NUMBER)
      ENDIF
      END
