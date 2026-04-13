      SUBROUTINE TRISLE(IOPTRA,DEFCOU,ILEG,IEN)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRACE DES LEGENDE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL GEORGE INRIA 1986
C  ...................................................................
      DIMENSION DIRECR(3),POSIT(3),XX(2),YY(2),DECAL(9),DEFCOU(4)
      CHARACTER*40 TEXTE(20),NOMNOP*72,NOMB*72,NOMCOO*72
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
         SAUTX  = DIFFX / 27.
         SAUTY  = DIFFY / 40.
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
         SAUTX = DIFFX / 30.
         SAUTY = DIFFY / 45.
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
         WRITE (TEXTE(1),'(A40)') NOMB(NUMBER)(1:40)
         CALL TRNOCA(TEXTE(1),40,POSIT,DIRECR,DIRECR)
         XX(1) = 0.
         XX(2) = DIFFX
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         YY(1) = POSIT(2)
         YY(2) = YY(1)
         CALL POLY2(XX,YY,2)
         WRITE (TEXTE(1),'(A29)') 'EQUATION DU PLAN DE COUPE :  '
         WRITE (TEXTE(2),'(A29)') 'EQUATION OF THE CUT''S PLANE :'
         WRITE (TEXTE(3),'(A29)') '( A*X + B*Y + C*Z + D = 0. ) '
         POSIT(2) = POSIT(2) - 2. * SAUTY
         CALL TRNOCA(TEXTE(ILANG+1),29,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 2. * SAUTY
         CALL TRNOCA(TEXTE(3),29,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 2. * SAUTY
         WRITE (TEXTE(1),'(G10.2,G10.2)') DEFCOU(1),DEFCOU(2)
         CALL TRNOCA(TEXTE(1),20,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 2. * SAUTY
         WRITE (TEXTE(1),'(G10.2,G10.2)') DEFCOU(3),DEFCOU(4)
         CALL TRNOCA(TEXTE(1),20,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 2. * SAUTY
C
         YY(1) = POSIT(2)
         YY(2) = YY(1)
         CALL POLY2(XX,YY,2)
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
         WRITE (TEXTE(1),'(G10.2,1X,G10.2)') XMAX,YMAX
         CALL TRNOCA(TEXTE(1),21,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         YY(1) = POSIT(2)
         YY(2) = YY(1)
         CALL POLY2(XX,YY,2)
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         WRITE (TEXTE(1),'(A23)') 'EXTREMA DU CHAMP B    : '
         WRITE (TEXTE(2),'(A23)') 'EXTREMA OF THE B FIELD :'
         CALL TRNOCA(TEXTE(ILANG+1),23,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         WRITE (TEXTE(1),'(G10.2,1X,G10.2)') VALMIN,VALMAX
         CALL TRNOCA(TEXTE(1),21,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         WRITE (TEXTE(1),'(A23)') 'EXTREMA DES ISOVALEURS :'
         WRITE (TEXTE(2),'(A23)') 'EXTREMA OF ISOVALUES  : '
         CALL TRNOCA(TEXTE(ILANG+1),23,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) - 1.5 * SAUTY
         WRITE (TEXTE(1),'(G10.2,1X,G10.2)') VMIN,VMAX
         CALL TRNOCA(TEXTE(1),21,POSIT,DIRECR,DIRECR)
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
         SAUTY = DIFFY / 5.
         DIRECR(1) = SAUTX
         DIRECR(2) = 0.
         DIRECR(3) = 0.
         POSIT(1) = 2. * SAUTX
         POSIT(2) = SAUTY
         POSIT(3) = 0.
         WRITE ( TEXTE(1) , '(I6,A14)' ) NEQUI,' ISOVALEURS   '
         WRITE ( TEXTE(2) , '(I6,A14)' ) NEQUI,' ISOVALUES    '
         CALL TRNOCA(TEXTE(ILANG+1),20,POSIT,DIRECR,DIRECR)
         POSIT(2) = POSIT(2) + 2. * SAUTY
         WRITE ( TEXTE(1) , '(A20)' ) ' COUPE PAR UN PLAN  '
         WRITE ( TEXTE(2) , '(A20)' ) ' PLANE''S CUT        '
         CALL TRNOCA(TEXTE(ILANG+1),20,POSIT,DIRECR,DIRECR)
      ELSE IF ( ILEG .EQ. 3 ) THEN
C        ---   MENU   ---
        IF(FCUR)THEN
C           ENTREES POSSIBLES SUR LE DEVICE
            IFEN = 6
            IF ( IELEG .EQ. 1 ) IFEN = 3
            CALL FENTR2(XMIF(IFEN),XMAF(IFEN),YMIF(IFEN),YMAF(IFEN))
            DIFFX = XMAF(IFEN) - XMIF(IFEN)
            DIFFY = YMAF(IFEN) - YMIF(IFEN)
            CALL MASQU2(0.,DIFFX,0.,DIFFY)
            CALL THICK(0.5)
            CALL LIMITS(0)
            CALL THICK(0.01)
            IF ( IELEG .EQ. 1 ) THEN
               SAUTX = DIFFX / 50.
               SAUTY = DIFFY / 19.
               DIRECR(1) = SAUTX
               DIRECR(2) = 0.
               DIRECR(3) = 0.
               POSIT(1) = 2. * SAUTX
               POSIT(2) = SAUTY
               POSIT(3) = 0.
               IF ( ILANG.EQ.1 ) THEN
                  TEXTE(3) = ' END           : 0 '
                  TEXTE(2) = ' CONTINUE      : 1 '
                  TEXTE(1) = ' HARDCOPY      : 9 '
               ELSE
                  TEXTE(3) = ' FINIR         : 0 '
                  TEXTE(2) = ' CONTINUER     : 1 '
                  TEXTE(1) = ' HARDCOPY      : 9 '
               END IF
               DO 1 J=1,3
                  JJ9 = J
                  CALL TRNOCA(TEXTE(JJ9),19,POSIT,DIRECR,DIRECR)
                  POSIT(2) = POSIT(2) + 2. * SAUTY
    1          CONTINUE
            ELSE
               SAUTX = DIFFX / 175.
               SAUTY = DIFFY / 3.
               DIRECR(1) = SAUTX
               DIRECR(2) = 0.
               DIRECR(3) = 0.
               POSIT(1) = SAUTX
               POSIT(2) = SAUTY
               POSIT(3) = 0.
               DO 2 J=1,8
                  DECAL(J) = 20.
    2          CONTINUE
               TEXTE(3) = ' CONTINUE : 1 '
               IF ( ILANG.EQ.1 ) THEN
                  TEXTE(1) = ' HARDCOPY : 9 '
                  TEXTE(2) = ' END : 0 '
               ELSE
                  TEXTE(1) = ' HARDCOPY : 9 '
                  TEXTE(2) = ' FINIR : 0 '
               END IF
               DO 3 J=1,3
                  CALL TRNOCA(TEXTE(J),15,POSIT,DIRECR,DIRECR)
                  POSIT(1) = POSIT(1) + DECAL(J) * SAUTX
    3          CONTINUE
            END IF
         ELSE
C           PAS D'ENTREES POSSIBLES SUR LE DEVICE
            RETURN
         END IF
      END IF
      END
