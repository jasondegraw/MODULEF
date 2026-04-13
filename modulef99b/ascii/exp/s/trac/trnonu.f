      SUBROUTINE TRNONU(NUM,IENUM,X,Y,DX,DY)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRACER LE NUMERO NUM EN X,Y POUR UNE BOITE DE TAILLE DX,DY
C  ---   IENUM : TYPE DU NUMERO A DESSINER
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :  PL.GEORGE INRIA 1986
C  ...................................................................
      CHARACTER*40 TEXTE
      DIMENSION POSIT(3),DIRECR(3)
      INTEGER PILE,COULRF
      REAL INFT
      EXTERNAL COULRF
C
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDI23
      COMMON/ COMTRM /XMIM(10,5),XMAM(10,5),YMIM(10,5),YMAM(10,5),
     +                PILE(10),IDEP
      COMMON/ COMTRO /NUMERO,IFIL(11),XFIL(60)
      COMMON/ COMTRZ /IEZOOM,XMIZ(10),XMAZ(10),YMIZ(10),YMAZ(10)
C
      NDI23 = 2
      CALL THICK(0.01)
      IF ( IENUM .EQ. 0 ) RETURN
C      ANGLE  = 0.7
      IF ( IENUM .EQ. 1 ) THEN
C         ELEMENTS :
          ICOUL = COULRF(1)
      ELSE IF ( IENUM .EQ. 2 ) THEN
C         POINTS :
          ICOUL = COULRF(1)
      ELSE IF ( IENUM .EQ. 3 ) THEN
C         NOEUDS :
          ICOUL = COULRF(1)
      ELSE IF ( IENUM .EQ. 4 ) THEN
C         SOUS-DOMAINE :
          ICOUL = COULRF(NUM)
      ELSE IF ( IENUM .EQ. 5 ) THEN
          PRINT*,'REFERENCES ( TOUTES )  ERREUR LOUCHE'
          RETURN
      ELSE IF ( IENUM .EQ. 6 ) THEN
C         REFERENCES ( POINTS )
          ICOUL = COULRF(NUM)
      ELSE IF ( IENUM .EQ. 7 ) THEN
C         REFERENCES ( NOEUDS )
          ICOUL = COULRF(NUM)
      ELSE IF ( IENUM .EQ. 8 ) THEN
C         REFERENCES ( ARETES )
          ICOUL = COULRF(NUM)
      ELSE
          RETURN
      END IF
      IF ( IEZOOM .EQ. 2 ) THEN
C        EFFACER :
         ICOUL = 0
      END IF
C        ---   CHOIX DE LA COULEUR AINSI DEFINIE   ---
      CALL LIGH3(-1,-1,ICOUL)
C
      NUMMA = PILE(NUMERO)
      X1 = XMIM(NUMERO,NUMMA)
      X2 = XMAM(NUMERO,NUMMA)
      Y1 = YMIM(NUMERO,NUMMA)
      Y2 = YMAM(NUMERO,NUMMA)
C     ---   NOMBRE DE CHIFFRE DE NUM :
      TEXTE = ' '
      WRITE ( TEXTE,'(I40)' ) NUM
      DO 1 IDEB=1,40
         IF ( TEXTE(IDEB:IDEB) .NE. ' '  .AND.
     +        TEXTE(IDEB:IDEB) .NE. '0' ) GO TO 2
    1 CONTINUE
      RETURN
    2 CONTINUE
      LONG = 41 - IDEB
      INFT  = MAX(  X2 - X1 , Y2 - Y1  ) / 250.
      SUPT  = 7. * INFT
C     ---   TAILLE DES CHIFFRES :
      DXX = SQRT(DX**2+DY**2)/8.
      SAUTX = MAX( MIN(DXX,SUPT),INFT )
C     ---   ECRITURE :
      DIRECR(1) = SAUTX
      DIRECR(2) = 0.
      DIRECR(3) = 0.
C     ---   POSITION :
      POSIT(1) = X  + SAUTX / 5.
      POSIT(2) = Y  + SAUTX / 4.
      POSIT(3) = 0.
      IF(IENUM.EQ.1.OR.IENUM.EQ.4)THEN
         POSIT(1) = X - FLOAT(LONG) * SAUTX / 2.
         POSIT(2) = Y - SAUTX / 2.
      ENDIF
      CALL TRNOCA(TEXTE(IDEB:40),LONG,POSIT,DIRECR,DIRECR)
      END
