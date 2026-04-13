      SUBROUTINE TRMCLE(IOPTRA,MAI2,MAI3,COL,VALEUR,NELE,ILEG,IEN,LARET)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRACE DES LEGENDE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL GEORGE INRIA 1986
C  ...................................................................
      DIMENSION MAI2(*),MAI3(*),VALEUR(*),NELE(9)
      DIMENSION DIRECR(3),POSIT(3),XX(2),YY(2),DECAL(9)
      CHARACTER*40 TEXTE(20),NOMNOP*72,NOMB*72,NOMCOO*72
      CHARACTER*4 MNEMON
      INTEGER PILE,IOPTRA(8)
      COMMON/ TRAVA1 /NTITRE(20),NDATE(2),NOMCRE(6),IFIL(5)
C     COMMONS POUR LE TRACE :
      COMMON/ COMTRO /NUMBER,JFIL(11),XFIL(60)
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDI23
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
      COMMON/ COMTRM /XMIM(10,5),XMAM(10,5),YMIM(10,5),YMAM(10,5),
     +                PILE(10),IDEP
      COMMON/ CTRQSD /NOMNOP(10),NOMB(10),NOMCOO(10)
      COMMON/ COMCHA /IELEM,LINDIC,IEQUI,NEQUI,NDSMT,NDT,NTAB4,IFLEC,
     +                VALMIN,VALMAX,SHRINK,RAPORT,FLECHE,VMIN,VMAX
      LOGICAL FCUR
      INTEGER COULRF,COL(*)
      EXTERNAL COULRF
C     ------------------------------------------------------------------
C     INQUIRE SI ENTREES POSSIBLES
      CALL INQCUR(FCUR)
      ILANG = IINFO('LANGUE')
      CALL THICK(0.01)
      NDI23 = 2
C
C        COULEUR DU TEXTE ET DES LIMITS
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
         SAUTY  = DIFFY / 100.
         DIRECR(1) = SAUTX
         DIRECR(2) = 0.
         DIRECR(3) = 0.
         POSIT(3)  = 0.
         POSIT(1) = 2. * SAUTX
         POSIT(2) = DIFFY - 2.5 * SAUTY
         CALL THICK(0.5)
         WRITE (TEXTE(1),'(A10)') 'MODULEF : '
         CALL TRNOCA(TEXTE(1),10,POSIT,DIRECR,DIRECR)
         CALL THICK(0.01)
         WRITE (TEXTE(1),'(4A4)') (NOMCRE(K),K=1,4)
         POSIT(1) = 10. * SAUTX + POSIT(1)
         CALL TRNOCA(TEXTE(1),10,POSIT,DIRECR,DIRECR)
         POSIT(1) = 2. * SAUTX
         POSIT(2) = POSIT(2) - 2.2 * SAUTY
         SAUTX = DIFFX / 30.
         SAUTY = DIFFY / 45.
         DIRECR(1) = SAUTX
         POSIT(1) = 2. * SAUTX
         WRITE (TEXTE(1),'(10A4)') (NTITRE(K),K=1,10)
         CALL TRNOCA(TEXTE(1),40,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 1.2 * SAUTY
         WRITE (TEXTE(1),'(2A4)') (NDATE(K),K=1,2)
         CALL TRNOCA(TEXTE(1),8,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 1.3 * SAUTY
         WRITE (TEXTE(1),'(A40)') NOMNOP(NUMBER)(1:40)
         CALL TRNOCA(TEXTE(1),40,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 1.3 * SAUTY
         WRITE (TEXTE(1),'(A40)') NOMCOO(NUMBER)(1:40)
         CALL TRNOCA(TEXTE(1),40,POSIT,DIRECR,DIRECR)
         IF ( NOMB(NUMBER) .NE. ' ' ) THEN
            POSIT(2) = POSIT(2) - 1.3 * SAUTY
            WRITE (TEXTE(1),'(A40)') NOMB(NUMBER)(1:40)
            CALL TRNOCA(TEXTE(1),40,POSIT,DIRECR,DIRECR)
         END IF
         XX(1) = 0.
         XX(2) = DIFFX
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         YY(1) = POSIT(2)
         YY(2) = YY(1)
         CALL POLY2(XX,YY,2)
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         NP = MAI3(3)
         WRITE (TEXTE(1),'(I6,A9)') NP,'   POINTS'
         CALL TRNOCA(TEXTE(1),15,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 1.3 * SAUTY
         NOE = MAI3(2)
         WRITE (TEXTE(1),'(I6,A9)') NOE,'   NOEUDS'
         WRITE (TEXTE(2),'(I6,A9)') NOE,'   NODES '
         CALL TRNOCA(TEXTE(ILANG+1),15,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 1.3 * SAUTY
         NE = MAI3(1)
         WRITE (TEXTE(1),'(I6,A11)') NE,'   ELEMENTS'
         CALL TRNOCA(TEXTE(1),17,POSIT,DIRECR,DIRECR)
         NSEG = NELE(2)
         IF ( NSEG .NE. 0 ) THEN
            POSIT(2) = POSIT(2) - 1.3 * SAUTY
            WRITE (TEXTE(1),'(I6,A11)') NSEG,'   SEGMENTS'
            CALL TRNOCA(TEXTE(1),17,POSIT,DIRECR,DIRECR)
         END IF
         NTRI = NELE(3)
         IF ( NTRI .NE. 0 ) THEN
            POSIT(2) = POSIT(2) - 1.3 * SAUTY
            WRITE (TEXTE(1),'(I6,A12)') NTRI,'   TRIANGLES'
            CALL TRNOCA(TEXTE(1),18,POSIT,DIRECR,DIRECR)
         END IF
         NQUA = NELE(4)
         IF ( NQUA .NE. 0 ) THEN
            POSIT(2) = POSIT(2) - 1.3 * SAUTY
            WRITE (TEXTE(1),'(I6,A14 )') NQUA,'   QUADRANGLES'
            CALL TRNOCA(TEXTE(1),20,POSIT,DIRECR,DIRECR)
         END IF
         NSUP = NELE(7)
         IF ( NSUP .NE. 0 ) THEN
            POSIT(2) = POSIT(2) - 1.3 * SAUTY
            WRITE (TEXTE(1),'(I6,A13 )') NSUP,'   S-ELEMENTS'
            CALL TRNOCA(TEXTE(1),19,POSIT,DIRECR,DIRECR)
         END IF
         POSIT(2) = POSIT(2) - 1.3 * SAUTY
         YY(1) = POSIT(2)
         YY(2) = YY(1)
         CALL POLY2(XX,YY,2)
         IF ( IOPTRA(2) .EQ. 2 ) THEN
            POSIT(2) = POSIT(2) - 1.5 * SAUTY
            NDL = NDT /100
            MNE = NDT - 100*NDL
            INTER = MNEMO(MNE,MNEMON,0)
            WRITE ( TEXTE(1) , '(A12 , I2 , A9 , A4 )' )
     +                      ' INCONNUE : ',NDL,'  MNEMO :',MNEMON
            WRITE ( TEXTE(2) , '(A12 , I2 , A12 , A4)' )
     +                  ' UNKNOWN : ',NDL, '  MNEMONIC :',MNEMON
            IF ( ILANG.EQ.1 ) THEN
               JJ = 2
            ELSE
               JJ = 1
            ENDIF
            CALL TRNOCA(TEXTE(JJ),33,POSIT,DIRECR,DIRECR)
            POSIT(2) = POSIT(2) - 1.3 * SAUTY
            NUM = IOPTRA(8)
            CALL LEGIS3(POSIT,DIFFY,DIFFX,SAUTY,COL,VALEUR,DIRECR,NUM)
         END IF
         IF ( IOPTRA(2) .EQ. 3 ) THEN
            POSIT(2) = POSIT(2) - 1.5 * SAUTY
            WRITE (TEXTE(1),'(A23)') 'EXTREMA DU CHAMP B    : '
            WRITE (TEXTE(2),'(A23)') 'EXTREMA OF THE B FIELD :'
            CALL TRNOCA(TEXTE(ILANG+1),23,POSIT,DIRECR,DIRECR)
            POSIT(2) = POSIT(2) - 1.5 * SAUTY
            WRITE (TEXTE(1),'(1P,G11.4,1X,1P,G11.4)') VALMIN,VALMAX
            CALL TRNOCA(TEXTE(1),23,POSIT,DIRECR,DIRECR)
            POSIT(2) = POSIT(2) - 1.5 * SAUTY
            WRITE (TEXTE(2),'(A23)') 'SCALE                 : '
            WRITE (TEXTE(1),'(A23)') 'ECHELLE               : '
            CALL TRNOCA(TEXTE(ILANG+1),23,POSIT,DIRECR,DIRECR)
            POSIT(2) = POSIT(2) - 1.5 * SAUTY
            WRITE (TEXTE(1),'(1P,G11.4,A7,1P,G11.4)') FLECHE,
     +                                      ' CM. = ',VALMAX
            WRITE (TEXTE(2),'(1P,G11.4,A7,1P,G11.4)') FLECHE,
     +                                      ' CM. = ',VALMAX
            CALL TRNOCA(TEXTE(ILANG+1),27,POSIT,DIRECR,DIRECR)
            YY(1) = POSIT(2) - 1.5 * SAUTY
            YY(2) = YY(1)
            CALL POLY2(XX,YY,2)
            POSIT(2) = POSIT(2) - 1.5 * SAUTY
         END IF
      ELSE IF ( ILEG .EQ. 2 ) THEN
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
         SAUTY = DIFFY / 3.
         IF ( IOPTRA(2) .NE. 0 ) SAUTY = DIFFY / 5.
         DIRECR(1) = SAUTX
         DIRECR(2) = 0.
         DIRECR(3) = 0.
         POSIT(1) = 2. * SAUTX
         POSIT(2) = SAUTY
         POSIT(3) = 0.
         TEXTE(1) = ' '
         TEXTE(2) = ' '
         TEXTE(3) = ' NUMERO ELEMENT     '
         TEXTE(4) = ' ELEMENT            '
         TEXTE(5) = ' NUMERO POINT       '
         TEXTE(6) = ' POINT              '
         TEXTE(7) = ' NUMERO NOEUD       '
         TEXTE(8) = ' NODES              '
         TEXTE(9) = ' NUMERO SOUS DOMAINE'
         TEXTE(10) = ' SUB-DOMAIN NUMBER  '
         TEXTE(11) = ' REFERENCE (TOUT)   '
         TEXTE(12) = ' REFERENCE (ALL)    '
         TEXTE(13) = ' REFERENCE (POINT)  '
         TEXTE(14) = ' REFERENCE (POINT)  '
         TEXTE(15) = ' REFERENCE (NOEUD)  '
         TEXTE(16) = ' REFERENCE (NODE)   '
         TEXTE(17) = ' REFERENCE (ARETE)  '
         TEXTE(18) = ' REFERENCE (EDGE)   '
         TEXTE(19) = ' REFERENCE (FACE)   '
         TEXTE(20) = ' REFERENCE (FACE)   '
         KK = 2 * IEN + 1 + ILANG
         CALL TRNOCA(TEXTE(KK),20,POSIT,DIRECR,DIRECR)
         IF ( IOPTRA(2) .EQ. 1 ) THEN
          WRITE ( TEXTE(1) , '(A14,1P,G11.4)' ) ' DEFORMEE * : ',RAPORT
          WRITE ( TEXTE(2) , '(A14,1P,G11.4)' ) ' DEFORMED * : ',RAPORT
            POSIT(2) = POSIT(2) + 2. * SAUTY
            CALL TRNOCA(TEXTE(ILANG+1),24,POSIT,DIRECR,DIRECR)
         END IF
         IF ( IOPTRA(2) .EQ. 2 ) THEN
            WRITE ( TEXTE(1) , '(I6,A14)' ) NEQUI,' ISOVALEURS   '
            WRITE ( TEXTE(2) , '(I6,A14)' ) NEQUI,' ISOVALUES    '
            POSIT(2) = POSIT(2) + 2. * SAUTY
            CALL TRNOCA(TEXTE(ILANG+1),20,POSIT,DIRECR,DIRECR)
         END IF
         IF ( IOPTRA(2) .EQ. 3 ) THEN
            WRITE ( TEXTE(1) , '(A14)' ) ' VITESSES     '
            WRITE ( TEXTE(2) , '(A14)' ) ' VELOCITY     '
            POSIT(2) = POSIT(2) + 2. * SAUTY
            CALL TRNOCA(TEXTE(ILANG+1),14,POSIT,DIRECR,DIRECR)
         END IF
      ELSE IF ( ILEG .EQ. 3 ) THEN
C        ---   MENU   ---
         IFEN = 6
         IF ( IELEG .EQ. 1 ) IFEN = 3
         IF ( IOPTRA(2) .EQ. 2 ) THEN
            CALL TRLEGE(IELEG,FCUR,XMIF(IFEN),XMAF(IFEN),
     +                             YMIF(IFEN),YMAF(IFEN),'ISOVALEURS')
         ELSE IF ( ABS(IOPTRA(2)) .EQ. 4 ) THEN
            CALL TRLEGE(IELEG,FCUR,XMIF(IFEN),XMAF(IFEN),
     +                             YMIF(IFEN),YMAF(IFEN),'COUPES2D  ')
         ELSE IF ( IOPTRA(2) .EQ. 3 ) THEN
            CALL TRLEGE(IELEG,FCUR,XMIF(IFEN),XMAF(IFEN),
     +                             YMIF(IFEN),YMAF(IFEN),'VITESSE2D ')
         ELSE
            CALL TRLEGE(IELEG,FCUR,XMIF(IFEN),XMAF(IFEN),
     +                             YMIF(IFEN),YMAF(IFEN),'MAILCOOR2D')
         END IF
      END IF
      END
