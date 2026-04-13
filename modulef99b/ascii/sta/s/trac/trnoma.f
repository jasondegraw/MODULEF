      SUBROUTINE TRNOMA(IELEG,INIT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  CALCUL DES MASQUES POUR LES OBJETS
C  ---    RECENTRAGE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     INIT : INITIALISATION AU PREMIER PASSAGE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE  INRIA 1986   B. MULLER 87
C  ...................................................................
      INTEGER PILE
C     COMMONS DE TRACE :
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XMIO(10),XMAO(10),
     +                      YMIO(10),YMAO(10),ZMIO(10),ZMAO(10)
      COMMON/ COMVRA /XMIV(10,5),XMAV(10,5),YMIV(10,5),YMAV(10,5)
      COMMON/ COMTRM /XMIM(10,5),XMAM(10,5),YMIM(10,5),YMAM(10,5),
     +                PILE(10),IDEP
      COMMON/ COMTRZ /IEZOOM,XMIZ(10),XMAZ(10),YMIZ(10),YMAZ(10)
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
C
      IF ( IDEP .EQ. 0 ) THEN
        IDEP = 1
        RETURN
      END IF
      NUMMA = PILE(NUMBER)
      X1 = XMIV(NUMBER,NUMMA)
      X2 = XMAV(NUMBER,NUMMA)
      Y1 = YMIV(NUMBER,NUMMA)
      Y2 = YMAV(NUMBER,NUMMA)
C     ---   PLACE NECESSAIRE POUR L'OBJET ( UNITE OBJET )
      DXM = ( X2 - X1 ) / 2.
      DYM = ( Y2 - Y1 ) / 2.
      XC  = X1 + DXM
      YC  = Y1 + DYM
C        ---   PLACE ECRAN DISPONIBLE : ( UNITE ECRAN )
      IFEN = 5
      IF ( IELEG .EQ. 1 ) IFEN = 1
      X1 = XMIF(IFEN)
      X2 = XMAF(IFEN)
      Y1 = YMIF(IFEN)
      Y2 = YMAF(IFEN)
      DXF = ( X2 - X1 ) / 2.
      DYF = ( Y2 - Y1 ) / 2.
C        ---   RECENTRAGE :
      IF ( DXM .NE. 0. ) THEN
        HX = DXF / DXM
      ELSE
        HX = DXF
      END IF
      HY = HX
      IF ( DYF .LT. DYM*HY ) THEN
        IF ( DYM .NE. 0 ) THEN
           HY = DYF / DYM
C        ELSE          OPTIM
C           DYM = 1.
        END IF
        HX = HY
      END IF
      IF ( HX .EQ. 0. .OR. HY .EQ. 0. ) THEN
        HX = 1.
        HY = 1.
      END IF
      DECAL = 1.10
C      PUSH
      XMIM(NUMBER,PILE(NUMBER)) = XC - DECAL * DXF / HX
      YMIM(NUMBER,PILE(NUMBER)) = YC - DECAL * DYF / HY
      XMAM(NUMBER,PILE(NUMBER)) = XC + DECAL * DXF / HX
      YMAM(NUMBER,PILE(NUMBER)) = YC + DECAL * DYF / HY
      IF ( INIT .EQ. -1) THEN
C        REMPLISSAGE AUTOMATIQUE DE LA PILE DE L'OBJET NUMBER
         DO 8 KK=1,5
            XMIM(NUMBER,KK)=XMIM(NUMBER,PILE(NUMBER))
            XMAM(NUMBER,KK)=XMAM(NUMBER,PILE(NUMBER))
            YMIM(NUMBER,KK)=YMIM(NUMBER,PILE(NUMBER))
            YMAM(NUMBER,KK)=YMAM(NUMBER,PILE(NUMBER))
    8    CONTINUE
      ENDIF
      END
