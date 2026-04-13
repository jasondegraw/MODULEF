      SUBROUTINE TRNOCA(TEXTE,NBRE,POSIT,DIRECR,DIREC2)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRACE DES CHAINES DE CARACTERES
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN : TEXTE,NBRE,POSIT,DIRECR,DIREC2
C     TEXTE  : CHAINE DE 40 CARACTERES
C     NBRE   : NOMBRE DE CARACTERES A TRACER
C     POSIT(1:3)  : POSITION D'ECRITURE
C     DIRECR(1:3) : DIRECTION D'ECRITURE, DEPLACEMENT ENTRE 2 CARACTERES
C     DIREC2(1:3) : DIRECTION D'ECRITURE DU BAS DU CARACTERE
C  OUT : TEXTE MIS A BLANC
C  EXTERNAL : SEGT2D OU SEGT3D (TRACE D'UNE LIGNE: A ECRIRE),
C             POLIC3 (POLICE CHOISIE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEURS : PL.GEORGE E.SALTEL  INRIA 1986
C  ...................................................................
      DIMENSION DIRECR(3),POSIT(3),DIREC2(3)
      INTEGER PILE
      CHARACTER TEXTE*(*)
      EXTERNAL SEGT2D,SEGT3D,POLIC3
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDIM
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XFIL(60)
      COMMON/ COMTRM /XMIM(10,5),XMAM(10,5),YMIM(10,5),YMAM(10,5),
     +                PILE(10),IDEP
      COMMON/ COMTRG /IOPTVU(10,5),OBS(10,5,3),PVU(10,5,3),
     +                ALPHA(10,5),BETA(10,5),ANGVI(10,5),ANGEL(10,5),
     +                IVERTI(10,5),DMIN(10,5),DMAX(10,5)
C
      IF ( NDIM .EQ. 2 ) THEN
         CALL INQMSQ(XMIN,XMAX,YMIN,YMAX)
         IF(    POSIT(1).LE.XMIN.OR.POSIT(1).GE.XMAX
     +      .OR.POSIT(2).LE.YMIN.OR.POSIT(2).GE.YMAX)THEN
            RETURN
         ENDIF
      ENDIF
      ANGLE = 0.
C     INQUIRE DE LA QUALITEE MAXI DU TEXTE
      CALL INQMQT(IMQT)
      IF(IMQT.EQ.0.OR.LUXE.EQ.0)THEN
C        QUALITEE MAXI DU TEXT = HARD WARE OU PAS LUXUEUX
         IF ( IELEG .EQ. 1 ) THEN
            IFEN = 2
            X1 = XMIF(IFEN)
            X2 = XMAF(IFEN)
            CALL DRW3TX(MIN(MAX(.1,(X2-X1)/45. ),0.7) ,0.,0)
         ELSE
            IFEN = 1
            X1 = XMIF(IFEN)
            X2 = XMAF(IFEN)
            CALL DRW3TX(MIN(MAX(.1,(X2-X1)/155. ),0.7) ,0.,0)
         END IF
         IF ( NDIM .EQ. 2 ) THEN
            CALL TXT2D(TEXTE,NBRE,POSIT(1),POSIT(2))
         ELSE IF ( NDIM .EQ. 3 ) THEN
            CALL TXT3D(TEXTE,NBRE,POSIT(1),POSIT(2),POSIT(3))
         END IF
      ELSE
C        QUALITEE MAXI DU TEXT = SOFT WARE OU LUXUEUX
         CALL DRAW3(0)
         IF ( NDIM .EQ. 2 ) THEN
            CALL STRSFT(TEXTE,NBRE,POSIT,DIRECR,DIREC2,ANGLE,
     +               0.55*DIRECR(1),0.70*DIRECR(1),SEGT2D,POLIC3)
         ELSE
            CALL PUSH
            CALL TRSL(-POSIT(1),-POSIT(2),0.)
            PI2 = 1.05708
            IMA = PILE(NUMBER)
            TETA = PI2 - BETA(NUMBER,IMA)
            CALL ROT(1,TETA)
            TETA = ALPHA(NUMBER,IMA) + PI2
            CALL ROT(3,TETA)
            CALL TRSL(POSIT(1),POSIT(2),POSIT(3))
            CALL PREPAR
            CALL STRSFT(TEXTE,NBRE,POSIT,DIRECR,DIREC2,ANGLE,
     +               0.55*DIRECR(1),0.70*DIRECR(1),SEGT3D,POLIC3)
            CALL PULL
         END IF
         CALL DRAW3(0)
      END IF
      END
