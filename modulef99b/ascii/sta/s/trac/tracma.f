      SUBROUTINE TRACMA(IELEG,IOPTRA)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  CALCUL DES MASQUES POUR LES OBJETS
C  ---    LEGER DECALAGE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN : LE CADRE DESSIN EST DEFINI PAR LA POSITION DES AXES ( XMIZ..)
C  --
C       PILE : 0 AU PREMIER APPEL ( POUR LE COMPTEUR DE PILE )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE  INRIA 1986
C  ...................................................................
      INTEGER PILE,IOPTRA(8)
C     COMMONS DE TRACE :
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XMIO(10),XMAO(10),
     +                      YMIO(10),YMAO(10),ZMIO(10),ZMAO(10)
      COMMON/ COMTRM /XMIM(10,5),XMAM(10,5),YMIM(10,5),YMAM(10,5),
     +                PILE(10),IDEP
      COMMON/ COMTRZ /IEZOOM,XMIZ(10),XMAZ(10),YMIZ(10),YMAZ(10)
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
C
      IF ( IDEP .EQ. 0 ) THEN
         IDEP = 1
         RETURN
      END IF
C     EXTREMA DEFINIS PAR LA GRADUATION : ( ZOOM OU PAS )
C     PUSH
      PILE(NUMBER) = PILE(NUMBER) + 1
      IF ( PILE(NUMBER) .EQ. 6 ) THEN
         PILE(NUMBER)     = 1
      END IF
      IMA = PILE(NUMBER)
      X1 = XMIZ(6)
      X2 = XMAZ(6)
      Y1 = YMIZ(6)
      Y2 = YMAZ(6)
C     ------   ECHELLE LINEAIRE OU LOG10   ---
      XMIG = X1
      XMAG = X2
      YMIG = Y1
      YMAG = Y2
      EPS = 1.E-06
      IF ( IOPTRA(5) .EQ. 1 ) THEN
         IF ( X1 .LE. 0. ) X1 = EPS
         X1 = LOG10(X1)
         INTX1 = INT(X1)
         IF ( X1 .GT. 0. ) THEN
            XMIG = 10.**INTX1
            X1 = INTX1
         ELSE
            XDIFF = INTX1 - X1
            IDECI = 0
            IF ( XDIFF .GT. 0. ) IDECI = 1
            INTX1 = INTX1 - IDECI
            XMIG = 10.**INTX1
            X1 = INTX1
         END IF
         IF ( X2 .LE. 0. ) X2 = EPS
         X2 = LOG10(X2)
         INTX2 = INT(X2)
         IF ( X2 .GT. 0. ) THEN
            XDIFF = X2 - INTX2
            IDECI = 0
            IF ( XDIFF .GT. 0. ) IDECI = 1
            INTX2 = INTX2 + IDECI
            XMAG = 10.**INTX2
            X2 = INTX2
         ELSE
            XMAG = 10.**INTX2
            X2 = INTX2
         END IF
      ELSE IF ( IOPTRA(5) .EQ. 2 ) THEN
         IF ( Y1 .LE. 0. ) Y1 = EPS
         Y1 = LOG10(Y1)
         INTY1 = INT(Y1)
         IF ( Y1 .GT. 0. ) THEN
            YMIG = 10.**INTY1
            Y1 = INTY1
         ELSE
            YDIFF = INTY1 - Y1
            IDECI = 0
            IF ( YDIFF .GT. 0. ) IDECI = 1
            INTY1 = INTY1 - IDECI
            YMIG = 10.**INTY1
            Y1 = INTY1
         END IF
         IF ( Y2 .LE. 0. ) Y2 = EPS
         Y2 = LOG10(Y2)
         INTY2 = INT(Y2)
         IF ( Y2 .GT. 0. ) THEN
            YDIFF = Y2 - INTY2
            IDECI = 0
            IF ( YDIFF .GT. 0. ) IDECI = 1
            INTY2 = INTY2 + IDECI
            YMAG = 10.**INTY2
            Y2 = INTY2
         ELSE
            YMAG = 10.**INTY2
            Y2 = INTY2
         END IF
      ELSE IF ( IOPTRA(5) .EQ. 3 ) THEN
         IF ( X1 .LE. 0. ) X1 = EPS
         X1 = LOG10(X1)
         INTX1 = INT(X1)
         IF ( X1 .GT. 0. ) THEN
            XMIG = 10.**INTX1
            X1 = INTX1
         ELSE
            XDIFF = INTX1 - X1
            IDECI = 0
            IF ( XDIFF .GT. 0. ) IDECI = 1
            INTX1 = INTX1 - IDECI
            XMIG = 10.**INTX1
            X1 = INTX1
         END IF
         IF ( X2 .LE. 0. ) X2 = EPS
         X2 = LOG10(X2)
         INTX2 = INT(X2)
         IF ( X2 .GT. 0. ) THEN
            XDIFF = X2 - INTX2
            IDECI = 0
            IF ( XDIFF .GT. 0. ) IDECI = 1
            INTX2 = INTX2 + IDECI
            XMAG = 10.**INTX2
            X2 = INTX2
         ELSE
            XMAG = 10.**INTX2
            X2 = INTX2
         END IF
         IF ( Y1 .LE. 0. ) Y1 = EPS
         Y1 = LOG10(Y1)
         INTY1 = INT(Y1)
         IF ( Y1 .GT. 0. ) THEN
            YMIG = 10.**INTY1
            Y1 = INTY1
         ELSE
            YDIFF = INTY1 - Y1
            IDECI = 0
            IF ( YDIFF .GT. 0. ) IDECI = 1
            INTY1 = INTY1 - IDECI
            YMIG = 10.**INTY1
            Y1 = INTY1
         END IF
         IF ( Y2 .LE. 0. ) Y2 = EPS
         Y2 = LOG10(Y2)
         INTY2 = INT(Y2)
         IF ( Y2 .GT. 0. ) THEN
            YDIFF = Y2 - INTY2
            IDECI = 0
            IF ( YDIFF .GT. 0. ) IDECI = 1
            INTY2 = INTY2 + IDECI
            YMAG = 10.**INTY2
            Y2 = INTY2
         ELSE
            YMAG = 10.**INTY2
            Y2 = INTY2
         END IF
      END IF
C
      XMIZ(IMA) = XMIG
      XMAZ(IMA) = XMAG
      YMIZ(IMA) = YMIG
      YMAZ(IMA) = YMAG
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
         IF ( IOPTRA(8) .EQ. 0 ) THEN
C           ---   DECALAGE :  OBJET = DESSIN ==> DEFORMABLE
            IF ( DXM .NE. 0. ) THEN
               HX = DXF / DXM
            ELSE
               HX = DXF
            END IF
            IF ( DYM .NE. 0. ) THEN
               HY = DYF / DYM
            ELSE
               HY = DYF
            END IF 
         ELSE
C           ---   DECALAGE :  OBJET = MATRICE ==> NON DEFORMABLE
            IF ( DXM .NE. 0. ) THEN
               HX = DXF / DXM
            ELSE
               HX = DXF
            END IF
            HY = HX
            IF ( DYF .LT. DYM*HY ) THEN
              IF ( DYM .NE. 0 ) THEN
                 HY = DYF / DYM
              END IF
              HX = HY
            END IF
            IF ( HX .EQ. 0. .OR. HY .EQ. 0. ) THEN
               HX = 1.
               HY = 1.
            END IF
         END IF
C
      DECAL = 1.40
      XMIM(NUMBER,IMA) = XC - DECAL * DXF / HX
      YMIM(NUMBER,IMA) = YC - DECAL * DYF / HY
      XMAM(NUMBER,IMA) = XC + DECAL * DXF / HX
      YMAM(NUMBER,IMA) = YC + DECAL * DYF / HY
      END
