      SUBROUTINE TNOPO2(ITEST,NOP5,COOR4,NCOPNP,NP,NE,ICHOIX,
     +                  CRITER,TARET,LONG,KFLAG)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRACE SOMMAIRE DU MAILLAGE 2D POUR VERIFICATION
C  ---
C  ...................................................................
C  PROGRAMMEUR : MEDIONI JEAN-LUC RNUR (DSCIT) DECEMBRE 1985
C  ...................................................................
C  LES PARAMETRES :
C  --------------
C  NOP5   : TABLEAU DECRIVANT LES ELEMENTS FINIS DU MAILLAGE
C  COOR4  : COORDONNEES DES SOMMETS DU MAILLAGE 2D
C  NP     : NOMBRE DE SOMMETS
C  NE     : NOMBRE D'ELEMENTS DU MAILLAGE 2D
C  ICHOIX : 0 MAILLAGE , 1 CONTOUR SEUL
C  SORTIE :
C  ITEST  : VAUT 1 SI LE PLAN NE COUPE PAS LE MAILLAGE 3D, 0 SINON
C ....................................................................
      DIMENSION XX(2),YY(2),NELE(7)
      DIMENSION COOR4(2,*)
      INTEGER NOP5(*),CRITER(LONG,2),TARET(4,LONG),KFLAG(NP)
      INTEGER PILE
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDI23
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XMIO(10),XMAO(10),
     +                YMIO(10),YMAO(10),ZMIO(10),ZMAO(10)
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
      COMMON/ COMTRM /XMIM(10,5),XMAM(10,5),YMIM(10,5),YMAM(10,5),
     +                PILE(10),IDEP
      COMMON/ COMTRZ /IEZOOM,FFIL(40)
      IMPRIM = IINFO('I')
C      FENETRE :
      IFEN = 5
      IF (IELEG .EQ. 1 ) IFEN = 1
      X1 = XMIF(IFEN)
      X2 = XMAF(IFEN)
      Y1 = YMIF(IFEN)
      Y2 = YMAF(IFEN)
      CALL FENTR2(X1,X2,Y1,Y2)
      CALL FENTRI(X1,X2,Y1,Y2)
      CALL THICK(0.01)
C
      IMA = PILE(NUMBER)
      X1 = XMIM(NUMBER,IMA)
      X2 = XMAM(NUMBER,IMA)
      Y1 = YMIM(NUMBER,IMA)
      Y2 = YMAM(NUMBER,IMA)
      CALL MASQU2(X1,X2,Y1,Y2)
      CALL MASQUI(X1,X2,Y1,Y2)
      CALL THICK(0.5)
      CALL LIMITS(0)
      CALL THICK(0.01)
C
      XMIN = XMIO(NUMBER)
      XMAX = XMAO(NUMBER)
      YMIN = YMIO(NUMBER)
      YMAX = YMAO(NUMBER)
      IF ( XMIN .EQ. XMAX .OR. YMIN .EQ. YMAX )  GOTO 4
C     ------   CONSTRUIRE LES ARETES   ------
      CALL CONSAR(NE,NP,NCOPNP,NELE,NOP5,NELE,CRITER,TARET,LONG,
     +                  LARET,KFLAG,'NOPO')
C
      DO 2 I=1,LARET
         NSOM2  = TARET(2,I)
         NSOM1  = TARET(1,I)
         INDIC = KFLAG(NSOM1)*KFLAG(NSOM2)
         IF ( ICHOIX .EQ. 1 ) THEN
            IF ( INDIC .EQ. 0 ) GO TO 2
         END IF
         CALL THICK(0.01)
         IF ( INDIC .EQ. 1 ) CALL THICK(0.5)
         XX(1) = COOR4( 1, NSOM1 )
         YY(1) = COOR4( 2, NSOM1 )
         XX(2) = COOR4( 1, NSOM2 )
         YY(2) = COOR4( 2, NSOM2 )
         CALL POLY2(XX,YY,2)
    2 CONTINUE
      CALL DSPLAY(0)
      ITEST = 0
      RETURN
    4 CONTINUE
      WRITE ( IMPRIM , 1001 )
      ITEST = 1
      RETURN
 1001 FORMAT(' %% WARNING TNOPO2 : MAILLAGE VIDE ( MAUVAISE COUPE ) ')
      END
