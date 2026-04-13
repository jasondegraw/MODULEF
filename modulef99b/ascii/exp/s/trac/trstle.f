      SUBROUTINE TRSTLE(IOPTRA,MAI2,MAI3,COL,VALEUR,NELE,ILEG,IEN,LARET)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRACE DES LEGENDE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL GEORGE INRIA 1986
C  ...................................................................
      DIMENSION MAI2(*),MAI3(*),NELE(9),VALEUR(*)
      DIMENSION DIRECR(3),POSIT(3),XX(2),YY(2),DECAL(9)
      CHARACTER*40 TEXTE(20),NOMNOP*72,NOMB*72,NOMCOO*72
      INTEGER PILE,IOPTRA(8),COL(*)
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
      COMMON/ COMSNU /SEUILP(5),COHES(5),FRICTI(5),XNU(3,10),NEPLAS
      LOGICAL FCUR
      INTEGER COULRF
      EXTERNAL COULRF
C     ------------------------------------------------------------------
C     INQUIRE SI ENTREES POSSIBLES
      CALL INQCUR(FCUR)
      CALL INBCOL(NBCOL)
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
         POSIT(2) = DIFFY - 3. * SAUTY
         CALL THICK(0.5)
         WRITE (TEXTE(1),'(A10)') 'MODULEF : '
         CALL TRNOCA(TEXTE(1),10,POSIT,DIRECR,DIRECR)
         CALL THICK(0.01)
         WRITE (TEXTE(1),'(4A4)') (NOMCRE(K),K=1,4)
         POSIT(1) = 10. * SAUTX + POSIT(1)
         CALL TRNOCA(TEXTE(1),10,POSIT,DIRECR,DIRECR)
         POSIT(1) = 2. * SAUTX
         POSIT(2) = POSIT(2) - 2. * SAUTY
         DIRECR(1) = SAUTX
         POSIT(1) = 2. * SAUTX
         WRITE (TEXTE(1),'(10A4)') (NTITRE(K),K=1,10)
         CALL TRNOCA(TEXTE(1),40,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 2. * SAUTY
         WRITE (TEXTE(1),'(2A4)') (NDATE(K),K=1,2)
         CALL TRNOCA(TEXTE(1),8,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 3. * SAUTY
         WRITE (TEXTE(1),'(A40)') NOMNOP(NUMBER)(1:40)
         CALL TRNOCA(TEXTE(1),40,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 3. * SAUTY
         WRITE (TEXTE(1),'(A40)') NOMCOO(NUMBER)(1:40)
         CALL TRNOCA(TEXTE(1),40,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 3. * SAUTY
         WRITE (TEXTE(1),'(A40)') NOMB(NUMBER)(1:40)
         CALL TRNOCA(TEXTE(1),40,POSIT,DIRECR,DIRECR)
         XX(1) = 0.
         XX(2) = DIFFX
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         YY(1) = POSIT(2)
         YY(2) = YY(1)
         CALL POLY2(XX,YY,2)
         POSIT(2) = POSIT(2) - 3. * SAUTY
         NP = MAI3(3)
         WRITE (TEXTE(1),'(I6,A9)') NP,'   POINTS'
         CALL TRNOCA(TEXTE(1),15,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 2. * SAUTY
         NOE = MAI3(2)
         WRITE (TEXTE(1),'(I6,A9)') NOE,'   NOEUDS'
         WRITE (TEXTE(2),'(I6,A9)') NOE,'   NODES '
         CALL TRNOCA(TEXTE(ILANG+1),15,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 2. * SAUTY
         NE = MAI3(1)
         WRITE (TEXTE(1),'(I6,A11)') NE,'   ELEMENTS'
         CALL TRNOCA(TEXTE(1),17,POSIT,DIRECR,DIRECR)
         NSEG = NELE(2)
         IF ( NSEG .NE. 0 ) THEN
            POSIT(2) = POSIT(2) - 2. * SAUTY
            WRITE (TEXTE(1),'(I6,A11)') NSEG,'   SEGMENTS'
            CALL TRNOCA(TEXTE(1),17,POSIT,DIRECR,DIRECR)
         END IF
         NTRI = NELE(3)
         IF ( NTRI .NE. 0 ) THEN
            POSIT(2) = POSIT(2) - 2. * SAUTY
            WRITE (TEXTE(1),'(I6,A12)') NTRI,'   TRIANGLES'
            CALL TRNOCA(TEXTE(1),18,POSIT,DIRECR,DIRECR)
         END IF
         NQUA = NELE(4)
         IF ( NQUA .NE. 0 ) THEN
            POSIT(2) = POSIT(2) - 2. * SAUTY
            WRITE (TEXTE(1),'(I6,A14 )') NQUA,'   QUADRANGLES'
            CALL TRNOCA(TEXTE(1),20,POSIT,DIRECR,DIRECR)
         END IF
         NSUP = NELE(7)
         IF ( NSUP .NE. 0 ) THEN
            POSIT(2) = POSIT(2) - 2. * SAUTY
            WRITE (TEXTE(1),'(I6,A13 )') NSUP,'   S-ELEMENTS'
            CALL TRNOCA(TEXTE(1),19,POSIT,DIRECR,DIRECR)
         END IF
         POSIT(2) = POSIT(2) - 2. * SAUTY
         YY(1) = POSIT(2)
         YY(2) = YY(1)
         CALL POLY2(XX,YY,2)
         POSIT(2) = POSIT(2) - 3. * SAUTY
         IF ( IOPTRA(2) .EQ. 1 ) THEN
            WRITE (TEXTE(1),'(A23)') 'CONTRAINTE MAXIMALE   : '
            WRITE (TEXTE(2),'(A23)') 'MAXIMAL STRESS        : '
            CALL TRNOCA(TEXTE(ILANG+1),23,POSIT,DIRECR,DIRECR)
            POSIT(2) = POSIT(2) - 3. * SAUTY
            WRITE (TEXTE(1),'(1P,G11.4)') VALMAX
            CALL TRNOCA(TEXTE(1),10,POSIT,DIRECR,DIRECR)
            POSIT(2) = POSIT(2) - 3. * SAUTY
            WRITE (TEXTE(2),'(A23)') 'SCALE                 : '
            WRITE (TEXTE(1),'(A23)') 'ECHELLE               : '
            CALL TRNOCA(TEXTE(ILANG+1),23,POSIT,DIRECR,DIRECR)
            POSIT(2) = POSIT(2) - 3. * SAUTY 
            IF ( IFLEC .EQ. 1  .OR.  IFLEC .EQ. - 1 ) THEN
               WRITE (TEXTE(1),'(1P,G11.4,A7,1P,G11.4)')
     +                         FLECHE,' CM. = ',VALMAX 
            ELSE
               WRITE (TEXTE(1),'(1P,G11.4,A7,A8)')
     +                         VMIN,' CM. : ','CONSTANT' 
            END IF
            CALL TRNOCA(TEXTE(1),27,POSIT,DIRECR,DIRECR)
         ELSE IF ( IOPTRA(2) .EQ. 2 ) THEN
            WRITE (TEXTE(1),'(A23)') 'TRESCA MAXIMALE       : '
            WRITE (TEXTE(2),'(A23)') 'MAXIMAL TRESCA STRESS : '
            CALL TRNOCA(TEXTE(ILANG+1),23,POSIT,DIRECR,DIRECR)
            POSIT(2) = POSIT(2) - 3. * SAUTY
            WRITE (TEXTE(1),'(1P,G11.4)') VALMAX
            CALL TRNOCA(TEXTE(1),10,POSIT,DIRECR,DIRECR)
            POSIT(2) = POSIT(2) - 3. * SAUTY
            IF ( NBCOL .LE. 8 ) THEN
              WRITE (TEXTE(2),'(A23)') 'DENSITY FACTOR        : '
              WRITE (TEXTE(1),'(A23)') 'FACTEUR DE DENSITE    : '
              CALL TRNOCA(TEXTE(ILANG+1),23,POSIT,DIRECR,DIRECR)
              POSIT(2) = POSIT(2) - 2.5 * SAUTY
              WRITE (TEXTE(1),'(1P,G11.4)') RAPORT
              CALL TRNOCA(TEXTE(1),10,POSIT,DIRECR,DIRECR)
            END IF
            NUM = IOPTRA(8) 
            CALL LEGIS3(POSIT,DIFFY,DIFFX,SAUTY,COL,VALEUR,DIRECR,NUM)
         ELSE IF ( IOPTRA(2) .EQ. 3 ) THEN
            WRITE (TEXTE(1),'(A23)') 'VON-MISES MAXIMALE    : '
            WRITE (TEXTE(2),'(A23)') 'MAXIMAL V-MISES STRESS :'
            CALL TRNOCA(TEXTE(ILANG+1),23,POSIT,DIRECR,DIRECR)
            POSIT(2) = POSIT(2) - 3. * SAUTY
            WRITE (TEXTE(1),'(1P,G11.4)') VALMAX
            CALL TRNOCA(TEXTE(1),10,POSIT,DIRECR,DIRECR)
            POSIT(2) = POSIT(2) - 3. * SAUTY
            IF ( NBCOL .LE. 8 ) THEN
              WRITE (TEXTE(2),'(A23)') 'DENSITY FACTOR        : '
              WRITE (TEXTE(1),'(A23)') 'FACTEUR DE DENSITE    : '
              CALL TRNOCA(TEXTE(ILANG+1),23,POSIT,DIRECR,DIRECR)
              POSIT(2) = POSIT(2) - 2.5 * SAUTY
              WRITE (TEXTE(1),'(1P,G11.4)') RAPORT
              CALL TRNOCA(TEXTE(1),10,POSIT,DIRECR,DIRECR)
            END IF
            NUM = IOPTRA(8) 
            CALL LEGIS3(POSIT,DIFFY,DIFFX,SAUTY,COL,VALEUR,DIRECR,NUM)
         ELSE IF ( IOPTRA(2) .EQ. 4 ) THEN
            WRITE (TEXTE(1),'(A23)') 'PLASTICITE V.MISES    : '
            WRITE (TEXTE(2),'(A23)') 'V.MISES PLASTICITY    : '
            CALL TRNOCA(TEXTE(ILANG+1),23,POSIT,DIRECR,DIRECR)
            POSIT(2) = POSIT(2) - 3. * SAUTY
            WRITE (TEXTE(1),'(1P,G11.4)') VALMAX
            CALL TRNOCA(TEXTE(1),10,POSIT,DIRECR,DIRECR)
         ELSE IF ( IOPTRA(2) .EQ. 5 ) THEN
            WRITE (TEXTE(1),'(A23)') 'PLASTICITE DR. PRAGER : '
            WRITE (TEXTE(2),'(A23)') 'DR. PRAGER PLASTICITY : '
            CALL TRNOCA(TEXTE(ILANG+1),23,POSIT,DIRECR,DIRECR)
            POSIT(2) = POSIT(2) - 3. * SAUTY
            WRITE (TEXTE(1),'(1P,G11.4)') VALMAX
            CALL TRNOCA(TEXTE(1),10,POSIT,DIRECR,DIRECR) 
            POSIT(2) = POSIT(2) - 1.5 * SAUTY
C
         ELSE IF (IOPTRA(2) .EQ. -2) THEN
C           ---   TEMPERATURE ISO   ---
            POSIT(2) = POSIT(2) - 1.5 * SAUTY
            WRITE ( TEXTE(1) , '(A14,A25)' )  ' TEMPERATURE :',
     +        ' ELEMENT NON CONFORME'
            WRITE ( TEXTE(2) , '(A14 , A24)' ) ' TEMPERATURE :',
     +             ' NO CONFORMING ELEMENT'
            IF ( ILANG.EQ.1 ) THEN
               JJ = 2
            ELSE
               JJ = 1
            ENDIF
            CALL TRNOCA(TEXTE(JJ),33,POSIT,DIRECR,DIRECR)
            POSIT(2) = POSIT(2) - 1.5 * SAUTY
            NUM = IOPTRA(8)
            CALL LEGIS3(POSIT,DIFFY,DIFFX,SAUTY,COL,VALEUR,DIRECR,NUM)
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
            WRITE (TEXTE(1),'(A25)') 'CONTRAINTES PRINCIPALES  '
            WRITE (TEXTE(2),'(A25)') 'MAIN STRESSES            '
          ELSE IF ( IOPTRA(2) .EQ. 2 ) THEN
            WRITE (TEXTE(1),'(A25)') 'CRITERE DE TRESCA        '
            WRITE (TEXTE(2),'(A25)') 'TRESCA''S CRITERIUM       '
          ELSE IF ( IOPTRA(2) .EQ. 3 ) THEN
            WRITE (TEXTE(1),'(A25)') 'CRITERE DE VON-MISES     '
            WRITE (TEXTE(2),'(A25)') 'VON-MISES''S CRITERIUM    '
          ELSE IF ( IOPTRA(2) .EQ. 4 ) THEN
            WRITE (TEXTE(1),'(I6,A20)') NEPLAS,' ELEMENTS PLASTIQUES '
            WRITE (TEXTE(2),'(I6,A20)') NEPLAS,' PLASTIC ELEMENTS    '
          ELSE IF ( IOPTRA(2) .EQ. 5 ) THEN
            WRITE (TEXTE(1),'(I6,A20)') NEPLAS,' ELEMENTS PLASTIQUES '
            WRITE (TEXTE(2),'(I6,A20)') NEPLAS,' PLASTIC ELEMENTS    '
         END IF 
         KK =  1 + ILANG
         POSIT(2) = POSIT(2) + 1.5 * SAUTY
         CALL TRNOCA(TEXTE(KK),26,POSIT,DIRECR,DIRECR) 
      ELSE IF ( ILEG .EQ. 3 ) THEN
C        ---   MENU   ---
         IFEN = 6
         IF ( IELEG .EQ. 1 ) IFEN = 3
         IF (IOPTRA(2) .EQ. -2) THEN
            CALL TRLEGE(IELEG,FCUR,XMIF(IFEN),XMAF(IFEN),YMIF(IFEN),
     +                        YMAF(IFEN),'TEMPERAT2D')
         ELSE IF (IOPTRA(2) .EQ. -3) THEN
            CALL TRLEGE(IELEG,FCUR,XMIF(IFEN),XMAF(IFEN),YMIF(IFEN),
     +                        YMAF(IFEN),'FLUX2D    ')
         ELSE
            CALL TRLEGE(IELEG,FCUR,XMIF(IFEN),XMAF(IFEN),YMIF(IFEN),
     +                        YMAF(IFEN),'CONTRAIN2D')
         END IF
      END IF
      END
