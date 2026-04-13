      SUBROUTINE TRPOLE(ILEG,IOPTRA,NPOINT,NLDM)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRACE DES LEGENDES
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE      INRIA         1987
C                G. ARNAUD       LET POITIERS  1991
C  ...................................................................
      DIMENSION DIRECR(3),POSIT(3),XX(2),YY(2),DECAL(9)
      CHARACTER*40 TEXTE(26),NOMNOP*72,NOMB*72,NOMCOO*72
      INTEGER PILE
      COMMON/ TRAVA1 /NTITRE(20),NDATE(2),NOMCRE(6),IFIL(5)
C     COMMONS POUR LE TRACE :
      COMMON/ COMTRO /NUMBER,JFIL(11),XFIL(60)
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDI23
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
      COMMON/ COMTRM /XMIM(10,5),XMAM(10,5),YMIM(10,5),YMAM(10,5),
     +                PILE(10),IDEP
      COMMON/ CTRQSD /NOMNOP(10),NOMB(10),NOMCOO(10)
      LOGICAL FCUR
      INTEGER COULRF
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
C        ---   LEGENDE GENERALE --------------------------------------
         IFEN = 2
         DIFFX = XMAF(IFEN) - XMIF(IFEN)
         DIFFY = YMAF(IFEN) - YMIF(IFEN)
         CALL FENTR2(XMIF(IFEN),XMAF(IFEN),YMIF(IFEN),YMAF(IFEN))
         CALL MASQU2(0.,DIFFX,0.,DIFFY)
         CALL THICK(0.5)
         CALL LIMITS(0)
         CALL THICK(0.01)
         CALL DRAW3(0)
         SAUTX  = DIFFX / 27.
         SAUTY  = DIFFY / 40.
         DIRECR(1) = SAUTX
         DIRECR(2) = 0.
         DIRECR(3) = 0.
         POSIT(3)  = 0.
         POSIT(1) = 2. * SAUTX
         POSIT(2) = DIFFY - 3. * SAUTY
         CALL THICK(0.5)
C NOM,TITRE,DATE,FICHIERS---------------------------------------------
         WRITE (TEXTE(1),'(A10)') 'MODULEF : '
         CALL TRNOCA(TEXTE(1),10,POSIT,DIRECR,DIRECR)
         CALL THICK(0.01)
         WRITE (TEXTE(1),'(4A4)') (NOMCRE(K),K=1,4)
         POSIT(1) = 10. * SAUTX + POSIT(1)
         CALL TRNOCA(TEXTE(1),10,POSIT,DIRECR,DIRECR)
         POSIT(1) = 2. * SAUTX
         POSIT(2) = POSIT(2) - 2. * SAUTY
         SAUTX = DIFFX / 30.
         SAUTY = DIFFY / 40.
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
         XX(1) = 0.
         XX(2) = DIFFX
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         YY(1) = POSIT(2)
         YY(2) = YY(1)
         CALL POLY2(XX,YY,2)
C
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         NP = NPOINT
         WRITE (TEXTE(1),'(I6,A9)') NP,'   POINTS'
         CALL TRNOCA(TEXTE(1),15,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         NP = NLDM
         WRITE (TEXTE(1),'(I6,A9)') NP,'   LIGNES'
         CALL TRNOCA(TEXTE(1),15,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 2. * SAUTY
         YY(1) = POSIT(2)
         YY(2) = YY(1)
         CALL POLY2(XX,YY,2)
C
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         WRITE (TEXTE(2),'(A21)') 'LEFT DOWN LOCATION : '
         WRITE (TEXTE(4),'(A21)') 'RIGHT TOP LOCATION : '
         WRITE (TEXTE(1),'(A21)') 'COIN BAS GAUCHE :    '
         WRITE (TEXTE(3),'(A21)') 'COIN HAUT DROIT :    '
         CALL TRNOCA(TEXTE(ILANG+1),21,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 2. * SAUTY
         NUMMA = PILE(NUMBER)
         XMIN = XMIM(NUMBER,NUMMA)
         YMIN = YMIM(NUMBER,NUMMA)
         WRITE (TEXTE(1),'(G10.2,G10.2)') XMIN,YMIN
         CALL TRNOCA(TEXTE(1),20,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 2. * SAUTY
         CALL TRNOCA(TEXTE(ILANG+3),21,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 2. * SAUTY
         XMAX = XMAM(NUMBER,NUMMA)
         YMAX = YMAM(NUMBER,NUMMA)
         WRITE (TEXTE(1),'(G10.2,G10.2)') XMAX,YMAX
         CALL TRNOCA(TEXTE(1),20,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         YY(1) = POSIT(2)
         YY(2) = YY(1)
         CALL POLY2(XX,YY,2)
      ELSE IF ( ABS(ILEG) .EQ. 2 ) THEN
C        ---   INDICATION SUR LES TRACES   ---
         IFEN = 4
         DIFFX = XMAF(IFEN) - XMIF(IFEN)
         DIFFY = YMAF(IFEN) - YMIF(IFEN)
         CALL FENTR2(XMIF(IFEN),XMAF(IFEN),YMIF(IFEN),YMAF(IFEN))
         CALL MASQU2(0.,DIFFX,0.,DIFFY)
         CALL THICK(0.5)
         CALL LIMITS(0)
         CALL THICK(0.01)
         SAUTX = DIFFX / 40.
         SAUTY = DIFFY / 5.
         DIRECR(1) = SAUTX
         DIRECR(2) = 0.
         DIRECR(3) = 0.
         POSIT(1) = 2. * SAUTX
         POSIT(2) = SAUTY
         POSIT(3) = 0.
C
         TEXTE( 1) = ' POINTS CARACTERISTIQUES '
         TEXTE( 2) = ' CARACTERISTICAL POINTS  '
         TEXTE( 3) = '      '
         TEXTE( 4) = '      '
         TEXTE( 5) = ' NUMERO DES POINTS       '
         TEXTE( 6) = ' NUMBER OF POINT         '
         TEXTE( 7) = ' REFERENCE DES POINTS    '
         TEXTE( 8) = ' REFERENCE NUMBER        '
C
         TEXTE( 9) = ' LIGNES CARACTERISTIQUES '
         TEXTE(10) = ' CARACTERISTICAL LINES   '
         TEXTE(11) = '      '
         TEXTE(12) = '      '
         TEXTE(13) = ' NUMERO DES LIGNES       '
         TEXTE(14) = ' NUMBER OF LINE          '
         TEXTE(15) = ' REFERENCE DES LIGNES    '
         TEXTE(16) = ' REFERENCE NUMBER        '
C
         TEXTE(17) = ' POINTS ET LIGNES CARAC. '
         TEXTE(18) = ' POINTS AND LINES        '
         TEXTE(19) = '      '
         TEXTE(20) = '      '
         TEXTE(21) = ' NUMERO POINTS ET LIGNES '
         TEXTE(22) = ' NUMBER OF LINE AND POINT'
         TEXTE(23) = ' REFERENCE POINTS ET LIGNES'
         TEXTE(24) = ' REFERENCE POINT AND LINE'
C
         KK = ILANG+1 + 8 * ( (IOPTRA-1)/3 )
         CALL TRNOCA(TEXTE(KK),27,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) + 2. * SAUTY
         KK = 3 + 2 * ( IOPTRA - 1 + (IOPTRA-1)/3 ) + ILANG
         CALL TRNOCA(TEXTE(KK),27,POSIT,DIRECR,DIRECR)
      ELSE IF ( ABS(ILEG) .EQ. 3 ) THEN
C        ---   MENU   ---
         IFEN = 6
         IF ( IELEG .EQ. 1 ) IFEN = 3
         CALL TRLEGE(IELEG,FCUR,XMIF(IFEN),XMAF(IFEN),YMIF(IFEN),
     +                          YMAF(IFEN),'POINTSCARA')
      END IF
      END
