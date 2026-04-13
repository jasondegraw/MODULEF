      SUBROUTINE TRNOL3(GEO2,ILEG,IEN,IPEIN,IOPTRA,RAPORT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRACE DES LEGENDE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL GEORGE INRIA 1986
C  ...................................................................
      INTEGER GEO2(*),IOPTRA(8)
      DIMENSION DIRECR(3),POSIT(3),XX(2),YY(2),PVUU(3),OBSS(3),DECAL(9)
      CHARACTER*40 TEXTE(20),NOMNOP*72,NOMB*72,NOMCOO*72
      INTEGER PILE
      COMMON/ TRAVA1 /NTITRE(20),NDATE(2),NOMCRE(6),IFIL(5)
C     COMMONS POUR LE TRACE :
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDI23
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
      COMMON/ COMTRM /XXX(200),PILE(10),IDEP
      COMMON/ CTRQSD /NOMNOP(10),NOMB(10),NOMCOO(10)
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XMIO(10),XMAO(10),
     +                      YMIO(10),YMAO(10),ZMIO(10),ZMAO(10)
      COMMON/ COMTRG /IOPTVU(10,5),OBS(10,5,3),PVU(10,5,3),
     +                ALPHA(10,5),BETA(10,5),ANGVI(10,5),ANGEL(10,5),
     +                IVERTI(10,5),DMIN(10,5),DMAX(10,5)
      COMMON/ COMTGZ /IEZOOM,CUBE(2,3),PVUNEW(3),ALFNEW,BETNEW
      LOGICAL FCUR,FFAC
      INTEGER COULRF
      EXTERNAL COULRF
C     ------------------------------------------------------------------
      ILANG = IINFO('LANGUE')
      CALL THICK(0.01)  
      NDI23 = 2
C     INQUIRE SI ENTREES POSSIBLES SUR LE DEVICE
      CALL INQCUR(FCUR)
C
C            COULEUR DU TEXTE ET DES LIMITS
      CALL LIGH3(-1,-1,COULRF(-2))
      IF ( ILEG .EQ. 1 ) THEN
C        ---   LEGENDE GENERALE ( TITRE, ... NOMBRE DE NOEUDS ...)   ---
         IFEN = 2
         DIFFX = XMAF(IFEN) - XMIF(IFEN)
         DIFFY = YMAF(IFEN) - YMIF(IFEN)
         CALL FENTR2(XMIF(IFEN),XMAF(IFEN),YMIF(IFEN),YMAF(IFEN))
         CALL MASQU2(0.,DIFFX,0.,DIFFY)
         CALL THICK(0.5)
         CALL LIMITS(0)
         CALL THICK(0.01)
         CALL DRAW3(0)
         SAUTX  = DIFFX / 32.
         SAUTY  = DIFFY / 50.
         DIRECR(1) = SAUTX
         DIRECR(2) = 0.
         DIRECR(3) = 0.
         POSIT(3)  = 0.
         POSIT(1) = 2. * SAUTX
         POSIT(2) = DIFFY - 2. * SAUTY
         TEXTE(1) = ' '
         CALL THICK(0.5)
         WRITE (TEXTE(1),'(A10)') 'MODULEF : '
         CALL TRNOCA(TEXTE(1),10,POSIT,DIRECR,DIRECR)
         CALL THICK(0.01)
         WRITE (TEXTE(1),'(4A4)') (NOMCRE(K),K=1,4)
         POSIT(1) = 10. * SAUTX + POSIT(1)
         CALL TRNOCA(TEXTE(1),10,POSIT,DIRECR,DIRECR)
         POSIT(1) = 2. * SAUTX
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         SAUTX = DIFFX / 30.
         SAUTY = DIFFY / 45.
         DIRECR(1) = SAUTX
         POSIT(1) = 2. * SAUTX
         WRITE (TEXTE(1),'(10A4)') (NTITRE(K),K=1,10)
         CALL TRNOCA(TEXTE(1),40,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         WRITE (TEXTE(1),'(2A4)') (NDATE(K),K=1,2)
         CALL TRNOCA(TEXTE(1),8,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 2. * SAUTY
         WRITE (TEXTE(1),'(A40)') NOMNOP(NUMBER)(1:40)
         CALL TRNOCA(TEXTE(1),40,POSIT,DIRECR,DIRECR)
         IF ( NOMB(NUMBER) .NE. ' ' ) THEN
            POSIT(2) = POSIT(2) - 2. * SAUTY
            WRITE (TEXTE(1),'(A40)') NOMB(NUMBER)(1:40)
            CALL TRNOCA(TEXTE(1),40,POSIT,DIRECR,DIRECR)
         END IF
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         XX(1) = 0.
         XX(2) = DIFFX
         YY(1) = POSIT(2)
         YY(2) = YY(1)
         CALL POLY2(XX,YY,2)
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         NP = GEO2(2)
         WRITE (TEXTE(1),'(I6,A9)') NP,'   POINTS'
         CALL TRNOCA(TEXTE(1),15,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         NBFAC = GEO2(4)
         WRITE (TEXTE(1),'(I6,A11)') NBFAC,'   FACES   '
         CALL TRNOCA(TEXTE(1),17,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         NBVOL = GEO2(5)
         WRITE (TEXTE(1),'(I6,A11)') NBVOL,'   VOLUMES '
         CALL TRNOCA(TEXTE(1),17,POSIT,DIRECR,DIRECR)
         NTETR = GEO2(8)
         IF ( NTETR .NE. 0 ) THEN
            POSIT(2) = POSIT(2) - 1.5 * SAUTY
            WRITE (TEXTE(2),'(I6,A13)') NTETR,'   TETRAEDRA '
            WRITE (TEXTE(1),'(I6,A13)') NTETR,'   TETRAEDRES'
            CALL TRNOCA(TEXTE(ILANG+1),25,POSIT,DIRECR,DIRECR)
         END IF
         NPENT = GEO2(9)
         IF ( NPENT .NE. 0 ) THEN
            POSIT(2) = POSIT(2) - 1.5 * SAUTY
            WRITE (TEXTE(2),'(I6,A13)') NPENT,'   PENTAEDRA '
            WRITE (TEXTE(1),'(I6,A13)') NPENT,'   PENTAEDRES'
            CALL TRNOCA(TEXTE(ILANG+1),25,POSIT,DIRECR,DIRECR)
         END IF
         NHEX = GEO2(10)
         IF ( NHEX .NE. 0 ) THEN
            POSIT(2) = POSIT(2) - 1.5 * SAUTY
            WRITE (TEXTE(2),'(I6,A13 )') NHEX,'   HEXAEDRA  '
            WRITE (TEXTE(1),'(I6,A13 )') NHEX,'   HEXAEDRES '
            CALL TRNOCA(TEXTE(ILANG+1),25,POSIT,DIRECR,DIRECR)
         END IF
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         NCCF = GEO2(14)
         WRITE (TEXTE(2),'(I6,A18 )') NCCF,'   COMPOSANT(S) O '
         WRITE (TEXTE(1),'(I6,A18 )') NCCF,'   COMPOSANTE(S) O'
         CALL TRNOCA(TEXTE(ILANG+1),30,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         NCFR = GEO2(15)
         WRITE (TEXTE(2),'(I6,A18 )') NCFR,'   COMPOSANT(S) B '
         WRITE (TEXTE(1),'(I6,A18 )') NCFR,'   COMPOSANTE(S) F'
         CALL TRNOCA(TEXTE(ILANG+1),30,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         YY(1) = POSIT(2)
         YY(2) = YY(1)
         CALL POLY2(XX,YY,2)
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         WRITE (TEXTE(2),'(A20)') 'LEFT DOWN LOCATION : '
         WRITE (TEXTE(1),'(A20)') 'POINT MINIMAL      : '
         CALL TRNOCA(TEXTE(ILANG+1),20,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         XMIN = XMIO(NUMBER)
         YMIN = YMIO(NUMBER)
         ZMIN = ZMIO(NUMBER)
         WRITE (TEXTE(1),'(1P,G10.3,1P,G10.3,1P,G10.3)') XMIN,YMIN,ZMIN 
         DIRECR(1) = 0.75 * SAUTX
         CALL TRNOCA(TEXTE(1),33,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         WRITE (TEXTE(2),'(A20)') 'RIGHT TOP LOCATION : '
         WRITE (TEXTE(1),'(A20)') 'POINT MAXIMAL      : '
         DIRECR(1) = SAUTX
         CALL TRNOCA(TEXTE(ILANG+1),20,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         XMAX = XMAO(NUMBER)
         YMAX = YMAO(NUMBER)
         ZMAX = ZMAO(NUMBER)
         WRITE (TEXTE(1),'(1P,G10.3,1P,G10.3,1P,G10.3)') XMAX,YMAX,ZMAX
         DIRECR(1) = 0.75 * SAUTX
         CALL TRNOCA(TEXTE(1),33,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         YY(1) = POSIT(2)
         YY(2) = YY(1)
         CALL POLY2(XX,YY,2)
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         WRITE (TEXTE(2),'(A23)') 'CARTESIAN OBSERVATOR  : '
         WRITE (TEXTE(1),'(A23)') 'OBSERVATEUR CARTESIEN : '
         DIRECR(1) = SAUTX
         CALL TRNOCA(TEXTE(ILANG+1),23,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         IMA = PILE(NUMBER)
         OBSS(1) = OBS(NUMBER,IMA,1)
         OBSS(2) = OBS(NUMBER,IMA,2)
         OBSS(3) = OBS(NUMBER,IMA,3)
         WRITE (TEXTE(1),'(1P,G10.3,1P,G10.3,1P,G10.3)') 
     +                                          OBSS(1),OBSS(2),OBSS(3)
         DIRECR(1) = 0.75 * SAUTX
         CALL TRNOCA(TEXTE(1),33,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 2. * SAUTY
         WRITE (TEXTE(2),'(A18)') 'VIEWED POINT    : '
         WRITE (TEXTE(1),'(A18)') 'POINT REGARDE   : '
         DIRECR(1) = SAUTX
         CALL TRNOCA(TEXTE(ILANG+1),18,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         PVUU(1) = PVU(NUMBER,IMA,1)
         PVUU(2) = PVU(NUMBER,IMA,2)
         PVUU(3) = PVU(NUMBER,IMA,3)
         WRITE (TEXTE(1),'(1P,G10.3,1P,G10.3,1P,G10.3)') 
     +                                          PVUU(1),PVUU(2),PVUU(3)
         DIRECR(1) = 0.75 * SAUTX
         CALL TRNOCA(TEXTE(1),33,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         YY(1) = POSIT(2)
         YY(2) = YY(1)
         CALL POLY2(XX,YY,2)
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         WRITE (TEXTE(2),'(A27)') 'SPHERICAL OBSERVATOR    :  '
         WRITE (TEXTE(1),'(A27)') 'OBSERVATEUR SPHERIQUE   :  '
         DIRECR(1) = SAUTX
         CALL TRNOCA(TEXTE(ILANG+1),27,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         PI = 3.1415926
         DX = OBSS(1) - PVUU(1)
         DY = OBSS(2) - PVUU(2)
         DZ = OBSS(3) - PVUU(3)
         VISEE = ATANG( DY , DX )
         XLONG = ( DX*DX + DY*DY )
         DIST  = SQRT( XLONG + DZ*DZ )
         XLONG = SQRT( XLONG )
         ELEVA = ATANG( DZ , XLONG )
         IF(ELEVA.GT.PI)THEN
           ELEVA=ELEVA-2.*PI
         ENDIF
C          ELEVATION ENTRE +PI  -PI
         IF ( ELEVA .GT. PI/2. ) THEN
            ELEVA = PI - ELEVA
            VISEE = VISEE + PI
         END IF
         IF ( ELEVA .LT. -PI/2. ) THEN
            ELEVA = - PI - ELEVA
            VISEE = VISEE + PI
         END IF
         IF ( VISEE .GT. 2.*PI ) THEN
            VISEE = VISEE - 2. * PI
         END IF
         IF ( VISEE .LT. - 2.*PI ) THEN
            VISEE = - VISEE - 2. * PI
         END IF
         ANGVI(NUMBER,IMA) = VISEE
         ANGEL(NUMBER,IMA) = ELEVA
         VISEE = 180. * VISEE / PI
         ELEVA = 180. * ELEVA / PI
         OUVER = 180. * ALPHA(NUMBER,IMA) / PI
         WRITE (TEXTE(1),'(1P,G10.3,1P,G10.3,1P,G10.3)') 
     +                                         VISEE,ELEVA,DIST
         DIRECR(1) = 0.75 * SAUTX
         CALL TRNOCA(TEXTE(1),33,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         WRITE (TEXTE(1),'(A27)') 'OUVERTURE :                '
         WRITE (TEXTE(2),'(A27)') 'APERTURE  :                '
         DIRECR(1) = SAUTX
         CALL TRNOCA(TEXTE(ILANG+1),27,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         WRITE (TEXTE(1),'(1P,G10.3)') OUVER
         CALL TRNOCA(TEXTE(1),10,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
CCC         YY(1) = POSIT(2)
CCC         YY(2) = YY(1)
CCC         CALL POLY2(XX,YY,2)
      ELSE IF ( ABS(ILEG) .EQ. 2 ) THEN
C        ---   INDICATION SUR LES NUMEROS TRACES   ---
         IFEN = 4
         DIFFX = XMAF(IFEN) - XMIF(IFEN)
         DIFFY = YMAF(IFEN) - YMIF(IFEN)
         CALL FENTR2(XMIF(IFEN),XMAF(IFEN),YMIF(IFEN),YMAF(IFEN))
         CALL MASQU2(0.,DIFFX,0.,DIFFY)
         CALL THICK(0.5)
         CALL LIMITS(0)
         CALL THICK(0.01)
         SAUTX = DIFFX / 40.
         SAUTY = DIFFY / 9.
         IF ( ILEG .EQ. - 2 ) SAUTY = DIFFY / 12.
         DIRECR(1) = SAUTX
         DIRECR(2) = 0.
         DIRECR(3) = 0.
         POSIT(1) = 8. * SAUTX / 3.
         POSIT(2) = 2. * SAUTY
         POSIT(3) = 0.
         TEXTE(1) = ' '
         TEXTE(2) = ' '
         TEXTE(3) = ' NUMERO ELEMENT     '
         TEXTE(4) = ' ELEMENT NUMBER     '
         TEXTE(5) = ' NUMERO POINT       '
         TEXTE(6) = ' POINT NUMBER       '
         TEXTE(7) = ' NUMERO NOEUD       '
         TEXTE(8) = ' NODE NUMBER        '
         TEXTE(9) = ' NUMERO SOUS DOMAINE'
         TEXTE(10) = ' SUB-DOMAIN NUMBER  '
         TEXTE(11) = ' REFERENCE (TOUT)   '
         TEXTE(12) = ' REFERENCE (EVERY)  '
         TEXTE(13) = ' REFERENCE (POINT)  '
         TEXTE(14) = ' REFERENCE (POINT)  '
         TEXTE(15) = ' REFERENCE (NOEUD)  '
         TEXTE(16) = ' REFERENCE (NODE)   '
         TEXTE(17) = ' REFERENCE (ARETE)  '
         TEXTE(18) = ' REFERENCE (EDGE)   '
         TEXTE(19) = ' REFERENCE (FACE)   '
         TEXTE(20) = ' REFERENCE (FACE)   '
         JJ = 2 * IEN + 1 + ILANG
         CALL TRNOCA(TEXTE(JJ),20,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) +  3. * SAUTY
         IOPT = IOPTRA(1) + IOPTRA(2)
         IF ( IOPT .EQ. 0 ) THEN
            TEXTE(1) = ' VERIFICATION         '
            TEXTE(2) = ' CHECK ONLY           '
         END IF
         IOPT = IOPTRA(1)
         CALL INQFAC(FFAC)
         TEXTE(3) = '+ ELIMINATION'
         IF ( IPEIN .EQ. 1  ) TEXTE(3) = '             '
         IF ( IOPT .EQ. 1 ) THEN
            TEXTE(1) = ' PEAU '//TEXTE(3)(1:13)
            TEXTE(2) = ' SKIN '//TEXTE(3)(1:13)
         ELSE IF ( IOPT .EQ. - 1 ) THEN
            TEXTE(1) = ' TOUTES ARETES DE LA PEAU     '
            TEXTE(2) = ' EVERY EDGES OF THE SKIN      '
         ELSE IF ( IOPT .EQ. 2 ) THEN
            TEXTE(1) = ' PEAU VUE '//TEXTE(3)(1:13)
            TEXTE(2) = ' VISIBLE SKIN'//TEXTE(3)(1:13)
         ELSE IF ( IOPT .EQ. - 2 ) THEN
            TEXTE(1) = ' PEAU VUE                     '
            TEXTE(2) = ' VISIBLE SKIN                 '
         ELSE IF ( IOPT .EQ. 3 ) THEN
            TEXTE(1) = ' PEAU NON VUE '//TEXTE(3)(1:13)
            TEXTE(2) = ' UNVISIBLE SKIN'//TEXTE(3)(1:13)
         ELSE IF ( IOPT .EQ. - 3 ) THEN
            TEXTE(1) = ' PEAU NON VUE                 '
            TEXTE(2) = ' UNVISIBLE SKIN               '
         ELSE IF ( IOPT .EQ. 4 ) THEN
            TEXTE(1) = ' PEAU SHRINKEE ENTIERE        '
            TEXTE(2) = ' SHRINKED SKIN                '
         ELSE IF ( IOPT .EQ. 5 ) THEN
            TEXTE(1) = ' PEAU SHRINKEE VUE            '
            TEXTE(2) = ' VISIBLE SHRINKED SKIN        '
         ELSE IF ( IOPT .EQ. 6 ) THEN
            TEXTE(1) = ' PEAU SHRINKEE NON VUE        '
            TEXTE(2) = ' UNVISIBLE SHRINKED SKIN      '
         ELSE IF ( IOPT .EQ. 7 ) THEN
            TEXTE(1) = ' TOUS LES ELEMENTS            '
            TEXTE(2) = ' EVERY ELEMENTS               '
         ELSE IF ( IOPT .EQ. 8 ) THEN
            TEXTE(1) = ' TOUS LES ELEMENTS SHRINKES   '
            TEXTE(2) = ' EVERY SHRINKED ELEMENTS      '
         END IF
         JJ = 1
         IF ( ILANG.EQ.1 ) JJ = 2
         CALL TRNOCA(TEXTE(JJ),30,POSIT,DIRECR,DIRECR)
         IF ( ILEG .EQ. - 2 ) THEN
          WRITE ( TEXTE(1) , '(A14,1P,G11.4)' ) ' DEFORMEE * : ',RAPORT
          WRITE ( TEXTE(2) , '(A14,1P,G11.4)' ) ' DEFORMED * : ',RAPORT
            POSIT(2) = POSIT(2) + 3. * SAUTY
            CALL TRNOCA(TEXTE(JJ),24,POSIT,DIRECR,DIRECR)
         END IF
      ELSE IF ( ILEG .EQ. 3 ) THEN
C        ---   MENU   ---
         IFEN = 6
         IF ( IELEG .EQ. 1 ) IFEN = 3
         CALL TRLEGE(IELEG,FCUR,XMIF(IFEN),XMAF(IFEN),
     +                          YMIF(IFEN),YMAF(IFEN),'MAILLAGE3D')
      END IF
      END
