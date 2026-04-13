      SUBROUTINE TRNON3(NUM,IENUM,X,Y,Z,DX,DY,DZ,REMPLI)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRACER LE NUMERO NUM EN X,Y,Z POUR UNE BOITE DE TAILLE DX,DY,DZ
C  ---   IENUM : TYPE DU NUMERO A DESSINER
C        REMPLI : UTILISE QUE POUR UN PERIPHERIQUE DISPOSANT
C                 DE MOINS DE DEUX COULEURS
C                 REMPLI = .TRUE. ON IMPRIME LES NUMEROS DANS LA COULEUR
C                 DU FOND
C                 SINON DANS L'AUTRE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :  PL.GEORGE INRIA 1986
C  ...................................................................
      CHARACTER*40 TEXTE
      DIMENSION POSIT(3),DIRECR(3)
      INTEGER PILE,COULRF
      REAL INFT
      LOGICAL REMPLI
      EXTERNAL COULRF
C
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDI23
      COMMON/ COMTRM /XMIM(10,5),XMAM(10,5),YMIM(10,5),YMAM(10,5),
     +                PILE(10),IDEP
      COMMON/ COMTRO /NUMERO,IFIL(11),XFIL(60)
      COMMON/ COMTRG /IOPTVU(10,5),OBS(10,5,3),PVU(10,5,3),
     +                ALPHA(10,5),BETA(10,5),ANGVI(10,5),ANGEL(10,5),
     +                IVERTI(10,5),DMIN(10,5),DMAX(10,5)
      COMMON/ COMTRZ /IEZOOM,XMIZ(10),XMAZ(10),YMIZ(10),YMAZ(10)
C
      NUM1 = NUM + 5
      NDI23 = 3
      CALL THICK(0.01)
      IF ( IENUM .EQ. 0 ) RETURN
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
          ICOUL = COULRF(NUM1)
      ELSE IF ( IENUM .EQ. 5 ) THEN
          ICOUL = COULRF(NUM1)
      ELSE IF ( IENUM .EQ. 6 ) THEN
C         REFERENCES ( POINTS )
          ICOUL = COULRF(NUM1)
      ELSE IF ( IENUM .EQ. 7 ) THEN
C         REFERENCES ( NOEUDS )
          ICOUL = COULRF(NUM1)
      ELSE IF ( IENUM .EQ. 8 ) THEN
C         REFERENCES ( ARETES )
          ICOUL = COULRF(NUM1)
      ELSE IF ( IENUM .EQ. 9 ) THEN
C         REFERENCES ( FACES )
          ICOUL = COULRF(NUM1)
      ELSE
          RETURN
      END IF
      IF (REMPLI) THEN
         CALL INBCOL(NBCOL)
         IF (NBCOL .LE. 2) THEN
             ICOUL = 0
         ENDIF
      ENDIF
      IF ( IEZOOM .EQ. 2 ) THEN
C        EFFACER :
         ICOUL = 0
      END IF
C        ---   CHOIX DE LA COULEUR AINSI DEFINIE   ---
      CALL LIGH3(-1,-1,ICOUL)
C
      CALL INQMSQ(X1,X2,Y1,Y2)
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
      IMA = PILE(NUMERO)
      IF (LUXE .EQ. 1 .OR. IENUM .EQ. 1 .OR. IENUM .EQ. 4) THEN
        DIST  = ( PVU(NUMERO,IMA,1) - OBS(NUMERO,IMA,1) )**2
        DIST = DIST + ( PVU(NUMERO,IMA,2) - OBS(NUMERO,IMA,2) )**2
        DIST = DIST + ( PVU(NUMERO,IMA,3) - OBS(NUMERO,IMA,3) )**2
        DIST = SQRT( DIST )
        INFT = 2. * INFT * DIST
        SUPT  = 7. * INFT
C     ---   TAILLE DES CHIFFRES :
        DXX = SQRT(DX**2+DY**2+DZ**2)/8.
        SAUTX = MAX( MIN(DXX,SUPT),INFT )
C     ---   ECRITURE :
        DIRECR(1) = SAUTX
      ELSE
        DIRECR(1) = 0.
      ENDIF
      DIRECR(2) = 0.
      DIRECR(3) = 0.
C     ---   POSITION :
      POSIT(1) = X
      POSIT(2) = Y
      POSIT(3) = Z
C      POSIT(1) = X  + SAUTX / 5.
C      POSIT(2) = Y  + SAUTX / 4.
C      POSIT(3) = Z
      IF(IENUM.EQ.1.OR.IENUM.EQ.4)THEN
         POSIT(1) = X - FLOAT(LONG) * SAUTX / 2.
         POSIT(2) = Y - SAUTX / 2.
      ENDIF
      CALL TRNOCA(TEXTE(IDEB:40),LONG,POSIT,DIRECR,DIRECR)
      END
