      SUBROUTINE TRNOPO(M,XM,DM,IPAS,NFNOPO,NINOPO,NFB,NIB,IOPTRA,
     +                  SHRINK,RAPORT,NTAB4,NCAS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DESSIN D'UNE S.D. NOPO
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  IPAS : COMPTEUR DE PASSAGE ( 1 AU PREMIER APPEL )
C  M,NFNOPO,NINOPO : SUPER TABLEAU ET S.D. MAILLAGE
C  IOPTRA : LES CHOIX POUR LE TRACE
C           IOPTRA(1)  : TRACE DU MAILLAGE INITIAL :
C                    0 : PAS DE TRACE
C                    1 : TRIANGULATION
C                    2 : CONTOUR SEUL
C                    3 : FRONTIERE REFERENCEE
C                    4 : TRIANGULATION SHRINKEE
C           IOPTRA(2)  : TRACE DU MAILLAGE DEFORME (NOPO+RAPORT*B)
C           IOPTRA(3)  : TRACE DES NUMEROS
C                    0 : PAS DE NUMEROS
C                    1 : ELEMENTS             , 2 : POINTS
C                    3 : NOEUDS               , 4 : SOUS-DOMAINES
C                    5 : TOUTES REFERENCES    , 6 : REFERENCES POINTS
C                    7 : REFERENCES NOEUDS    , 8 : REFERENCES ARETES
C           IOPTRA(4)  : SELECTION DES NUMEROS DE REFERENCES OU S-D
C                    0 : TOUS LES NUMEROS
C                    N : LE NUMERO N SEULEMENT
C           IOPTRA(5)  : TYPE DE TRAIT POUR LE MAILLAGE INITIAL
C           IOPTRA(6)  : IDEM POUR LE DEFORME
C  SHRINK : COEFFICIENT DE REDUCTION ( < 1. )
C  NFB,NIB,RAPORT,NTAB4,NCAS : S.D. SOLUTION, RAPPORT D'ECHELLE,
C                            NUMERO DU TABLEAU B4, CAS DE CHARGE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE  E. SALTEL  INRIA 1986
C  ...................................................................
      DIMENSION M(*),IOPTRA(8),XM(*),NINOPO(10),NFB(10),NIB(10)
      INTEGER PILE,IBUF(1)
      CHARACTER*8 DATE,DATES,KINFO*80,OUINON*4,TEXTE*30,CHAR4*4
      CHARACTER*1 NEWCHA,CAR
      DIMENSION NZNOPO(19),NZB(16),POSIT(3),DIRECR(3),NELE(9)
      DOUBLE PRECISION DM(*)
      LOGICAL ITEST,ISORT,FFAC,FCUR
      COMMON/TRAVA1/NTITRE(20),NDATE(2),NOMCRE(6),IFIL(5)
C     ******  COMMON POUR LE TRACE :
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDI23
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XMIO(10),XMAO(10),
     +                      YMIO(10),YMAO(10),ZMIO(10),ZMAO(10)
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
      COMMON/ COMTRM /XMIM(10,5),XMAM(10,5),YMIM(10,5),YMAM(10,5),
     +                PILE(10),IDEP
      COMMON/ COMTRZ /IEZOOM,XMIZ(10),XMAZ(10),YMIZ(10),YMAZ(10)
      COMMON/ COMTRA /LONGTA(10),IARET(10),LARET(10),IARDEP(10),
     +                LARDEP(10),IAPO(10)


      include 'key_board.ins'


C
  100 FORMAT(' %% ERREUR TRNOPO : B EN ACCES DIRECT NON PROGRAMME ')
  200 FORMAT(' %% ERROR TRNOPO : B IN DIRECT ACCES  NOT POSSIBLE ')
C     FORMAT(' CONTINUER ?') VOIR A LA FIN ( TERMINAL IMPRIMANTE )
      TEXTE  = ' '
      IMPRIM = IINFO('IMPRIMANTE')
      ILANG  = IINFO('LANGUE')
      IDIR   = 0
      IF ( IPAS .LT. 0 ) THEN
         IF ( IPAS .EQ. - 1 ) THEN
            IPAS = - IPAS
            IDIR = 1
         ELSE
            IPAS = 1
            IDIR = 2
         END IF
      END IF
      CALL CLEAN
      IF ( IPAS .EQ. 1 ) THEN
C        ++++++   INITIALISATION DU TRACE   ++++++
C        INQUIRE SI EFFACEMENT SELECTIF
         CALL INQFAC(FFAC)
C        INQUIRE SI INPUT SUR CE DEVICE
         CALL INQCUR(FCUR)
C        INITIALISATION DES INDICES DES COULEURS
         CALL INICOL
         CALL CLIP(.TRUE.)
         DO 1 I=1,10
C           ---   REPERER LES ARETES DEJA CONSTRUITE :
            LONGTA(I) = - 1
    1    CONTINUE
      ELSE
C        INQUIRE SI EFFACEMENT SELECTIF
         CALL INQFAC(FFAC)
C        INQUIRE SI INPUT SUR CE DEVICE
         CALL INQCUR(FCUR)
      END IF
C     ---   RECUPERATION DE LA DATE DU JOUR :
      DATES = KINFO('DATE')
      DATE = DATES(5:6)//'/'//DATES(3:4)//'/'//DATES(1:2)
      DO 2 K=1,2
         K1 = 4 * ( K - 1 ) + 1
         K2 = 4 * K
         NDATE(K) = ICHAR4( DATE(K1:K2) )
    2 CONTINUE
    3 CONTINUE
C        ---  RESTITUER LA SD NOPO :
         NIVEAU = NINOPO(NUMBER)
         CALL SDREST(M,'NOPO',NFNOPO,NIVEAU,NZNOPO,19,NCNOPO,ICNOPO)
         IAN0 = M(ICNOPO + 2 )
         IAN2 = M(ICNOPO + 8 )
         IAN4 = M(ICNOPO + 14 )
         IAN5 = M(ICNOPO + 17 )
         DO 4 K=1,20
            NTITRE(K) = M( IAN0 + K - 1 )
    4    CONTINUE
         DO 5 K=1,6
            NOMCRE(K) = M( IAN0 + 21 + K )
    5    CONTINUE
C        ---  RESTITUER LA SD B SI BESOIN :
         IEB = 0
         NFBKK = 0
         IF ( IOPTRA(2) .NE. 0 ) THEN
            IEB = 1
            NIVEAU = NIB(NUMBER)
            NFBKK  = NFB(NUMBER)
            CALL SDREST(M,'B   ',NFBKK,NIVEAU,NZB,16,NCB,ICB)
            IAB2 = M(ICB + 8 )
            IAB4 = M(ICB + 14 )
            IF ( NFBKK .LT. 0 ) THEN
               IF ( ILANG .EQ. 1 ) WRITE (IMPRIM,200)
               IF ( ILANG .EQ. 0 ) WRITE (IMPRIM,100)
               STOP
            END IF
         ELSE
            IAB2 = 1
            IAB4 = 1
         END IF
C        ---   MIN ET MAX DE L'OBJET :
         CALL TRNOMM(M,M,NUMBER,M(IAN2),M(IAN4),M(IAN5),IEB,NFBKK,
     +         M(IAB2),M(IAB4),M(IAB4),IACNB,NTAB4,NCAS,RAPORT)
C
C        INITIALISATION DES VRAIS MASQUES
C
         CALL REMPMA(LONGTA(NUMBER),IPAS)
C        ---   LES FENETRES :
         CALL TRNOFE(IELEG)
   18    CONTINUE
C        ---   LES MASQUES :
         CALL TRNOMA(IELEG,LONGTA(NUMBER))
C
C        ---   CONSTRUIRE LES ARETES ( SAUF SI ELLES EXISTENT ) :
C
         IF ( LONGTA(NUMBER) .EQ. - 1 ) THEN
            NCOPNP = M( IAN2 + 3 )
            NE     = M( IAN2 + 4 )
            NP     = M( IAN2 + 21 )
C           ---   LE NOM DU TABLEAU FLAGANT LES POINTS DU CONTOUR :
            WRITE (OUINON,'(A3,I1)') 'XP0',NUMBER-1
            CALL READRE(1,OUINON,IAD,     NP,M,NRET)
            IAPO(NUMBER) = IAD
            CALL MAXTAM(M,IAD,LONG)
            LONGUE = ( LONG - 10 ) / 6
            LONGTA(NUMBER) = LONGUE
C           ---   LE NOM DU TABLEAU DES ARETES DE L'OBJET :
            WRITE (OUINON,'(A3,I1)') 'AO0',NUMBER-1
            CALL READRE(1,OUINON,IAD,4*LONGUE,M,NRET)
            CALL READRE(1,'XTRI',ITRI, 2*LONGUE,M,NRET)
            CALL CONSAR(NE,NP,NCOPNP,NELE,M(IAN5),M(IAN5),M(ITRI),
     +                  M(IAD),LONGUE,LAR,M(IAPO(NUMBER)),'NOPO')
            LARET(NUMBER) = LAR
            CALL TUER('XTRI',M)
            CALL READRE(1,OUINON,IAD,4*LAR,M,NRET)
            IARET(NUMBER) = IAD
C           ---   LE NOM DU TABLEAU DES ARETES DE L'ETOILE :
            WRITE (OUINON,'(A3,I1)') 'AE0',NUMBER-1
            CALL READRE(1,OUINON,IADD,MAX(4*LAR,100),M,NRET)
            IARDEP(NUMBER) = IADD
         END IF
         IOPTR3 = IOPTRA(3)
   69    CONTINUE
         IOPTR1 = IOPTRA(1)
         IF ( IEZOOM .NE. 2 .AND. IEZOOM.NE.4) THEN
            IAR = IARET(NUMBER)
            LAR = LARET(NUMBER)
         ELSE
            IAR = IARDEP(NUMBER)
            LAR = LARDEP(NUMBER)
            IF ( IOPTR1 .NE. 1  .AND.  IOPTR1 .NE. 4 ) THEN
               IOPTRA(1) = 1
            END IF
         END IF
    6    CONTINUE
         CALL TRNOGE(M,M(IAN2),M(IAN4),M(IAN5),IOPTRA,
     +               SHRINK,M(IAR),LAR,M(IACNB),NUMBER,RAPORT)
         IOPTRA(1) = IOPTR1
         IOPTRA(3) = IOPTR3
C     ---   MENU :
      IEN  = 0
      ILEG = 3
      IF ( IOPTRA(2) .NE. 0 ) ILEG = - 3
      IF ( IEZOOM.NE.2 .AND. IEZOOM.NE.4 )
     +                  CALL TRNOLE(M(IAN2),ILEG,IEN,LAR,RAPORT)
      ISAVZ=IEZOOM
      IEZOOM = 0
      CALL DSPLAY(0)
      IF ( IDIR .EQ. 2 ) GO TO 11
   19 CONTINUE
      IF(FCUR)THEN
C         ENTREES POSSIBLES SUR LE DEVICE
          IMA = PILE(NUMBER)
C         !!!  SI GETXYC NE MARCHE PAS ( PAS DE SOURIS ) :
C              UTILISER NEW A LA PLACE DE NEWCHA       !!!
C              CALL LIBENT(NEW)
          CALL GETXYC(X1,Y1,NEWCHA) 
          IF ( NEWCHA .EQ. '?' ) THEN 
             CALL TRMENU('TRNOXX 2D ',IOPTRA(2))
             GO TO 19
          ELSE IF ( NEWCHA .EQ. '0' ) THEN
C            --- FINIR  ---------------------------------------------
C             NEW = 0
             GO TO 11
          ELSE IF ( NEWCHA .EQ. '1' ) THEN
C            --- NOUVEAU TRACE   ------------------------------------
C             NEW    = 1
             IPAS   = 2
             IEZOOM = 0
             RETURN
          ELSE IF ( NEWCHA .EQ. '2' ) THEN
C            --- VUE SUIVANTE (PUSH)  -------------------------------
C             NEW = 2
             PILE(NUMBER) = PILE(NUMBER) + 1
             IF ( PILE(NUMBER) .GE. 6 ) THEN
                PILE(NUMBER) = 1
             END IF
             CALL CLEAN
             IAR = IARET(NUMBER)
             LAR = LARET(NUMBER)
             GOTO 6
          ELSE IF ( NEWCHA .EQ. '3' ) THEN
C            ---  VUE PRECEDANTE (PULL)  ----------------------------
C             NEW = 3
             PILE(NUMBER) = PILE(NUMBER) - 1
             IF ( PILE(NUMBER) .LE. 0 ) THEN
                PILE(NUMBER) = 5
             END IF
             CALL CLEAN
             IAR = IARET(NUMBER)
             LAR = LARET(NUMBER)
             GOTO 6
          ELSE IF ( NEWCHA .EQ. '4' .OR. NEWCHA .EQ. REDRAW ) THEN
C            --- RAFRAICHIR  IL FAUDRAIT TENIR COMPTE D'UN CHANGEMENT
c            ---------  EVENTUEL DE TAILLE DE LA FENETRE... --------------
C             NEW = 4
             CALL CLEAN
             IF ( LAR .EQ. 0 ) THEN
C                IAR = IARET(NUMBER)   OPTIM
C                LAR = LARET(NUMBER)
             END IF
             GOTO 69
          ELSEIF(NEWCHA.EQ.RESIZE)THEN
             GOTO 19
          ELSE IF ( NEWCHA .EQ. '5' ) THEN
C            ---   ZOOM +    ----------------------------------------
C             NEW = 5
             CALL ZOOMPL(X1,Y1,1)
             GOTO 18
          ELSE IF ( NEWCHA .EQ. 'M' ) THEN
C            ---   ZOOM + MANUELLE   --------------------------------
             CALL ZOOMPL(X1,Y1,0)
C             NEW = 5
             GOTO 18
          ELSE IF ( NEWCHA .EQ. '6' ) THEN
C            ---   ZOOM -   -----------------------------------------
C             NEW = 6
             CALL ZOOMMO(X1,Y1,IMA)
             GOTO 18
          ELSE IF ( NEWCHA .EQ. '7' ) THEN
C            ---   BOUGER UN POINT   --------------------------------
C             NEW = 7
             IF(IEB.EQ.1)THEN
               IF ( ILANG.EQ.1 ) THEN
                  WRITE(IMPRIM,*)'ILLEGAL OPERATION IN THIS CASE'
               ELSE
                  WRITE(IMPRIM,*)'OPERATION ILLICITE DANS CE CAS'
               END IF
               GOTO 19
             ENDIF
             IF ( IOPTRA(1) .NE. 1  .AND.  IOPTRA(1) .NE. 4 ) THEN
                IOPTRA(1) = 1
                IOPTRA(3) = 0
                IOPTR1 = 1
                GO TO 6
             END IF
C            CALL GETXY(X1,Y1)
             IKAS   = 1
             LONGUE = MAX(LARET(NUMBER),100)
             IAR    = IARDEP(NUMBER)
             IAP    = IAPO(NUMBER)
             CALL TRNODE(IKAS,X1,Y1,NUMBER,M(IAN2),M(IAN4),M(IAN5),
     +                   M(IAP),IPOIN,M(IAR),LONGUE,LAR,IER)
             LARDEP(NUMBER) = LAR
C              ANCIENNES COORDONNEES
             NDIM = M(IAN2)
             XX = XM(IAN4-1+ NDIM * IPOIN -1 )
             YY = XM(IAN4-1+ NDIM * IPOIN    )
             IF ( ILANG.EQ.1 ) THEN
                WRITE(IMPRIM,*) 'OLD LOCATION    : ',XX,YY
             ELSE
                WRITE(IMPRIM,*) 'ANCIENNES COORDONNEES : ',XX,YY
             END IF
             IF ( IER .EQ. 1 ) THEN
                GO TO 19
             END IF
C            CALL GETXY(X2,Y2)
             CALL GETXYC(X2,Y2,CAR)
             IKAS = 2
             IF ( MODSD(NUMBER) .EQ. 0 ) THEN
                 L4 = M( ICNOPO + 15 )
                 OUINON = CHAR4(NCNOPO)
                 WRITE (OUINON,'(A3,A1)') OUINON(1:3),'S'
                 CALL READRE(2,OUINON,IASAUV,L4,M,IRET)
                 CALL TRTATA(M(IAN4),M(IASAUV),L4)
             END IF
             CALL TRNODE(IKAS,X2,Y2,NUMBER,M(IAN2),M(IAN4),M(IAN5),
     +                   M(IAP),IPOIN,M(IAR),LONGUE,LAR,IER)
             LARDEP(NUMBER) = LAR
             IF ( IER .EQ. 1 )THEN
                IF ( LAR .EQ. 0 ) IEZOOM = 0
                GO TO 19
             ELSE
C              POUR EFFACER LES ANCIENNES ARETES
                IEZOOM = 2
                IOPTR1 = IOPTRA(1)
                IF ( IOPTR1 .NE. 1  .AND.  IOPTR1 .NE. 4 ) THEN
                    IOPTRA(1) = 1
                END IF
                CALL TRNOGE(M,M(IAN2),M(IAN4),M(IAN5),IOPTRA,
     +                      SHRINK,M(IAR),LAR,M(IACNB),NUMBER,RAPORT)
                IOPTRA(1) = IOPTR1
                IEZOOM = 4
                MODSD(NUMBER) = IASAUV
                XM(IAN4-1+ NDIM * IPOIN -1 ) = X2
                XM(IAN4-1+ NDIM * IPOIN    ) = Y2
C                IMPRESSION DES COORDONNEES MODIFIEES
                IF (ILANG.EQ.1 ) THEN
                   WRITE(IMPRIM,*) 'NEW LOCATION    : ',X2,Y2
                ELSE
                   WRITE(IMPRIM,*) 'NOUVELLES COORDONNEES : ',X2,Y2
                END IF
                GOTO 69
             END IF
          ELSE IF ( NEWCHA .EQ. '8' ) THEN
C            --- SOFT COPY   ---------------------------------------
C             NEW = 8
             IEZOOM=ISAVZ
C            SAUVETAGE DU CONTEXTE
             CALL SOFOPE(ITERM,IPAR,IELEG)
             CALL TRNOMA(IELEG,LONGTA(NUMBER))
             IF ( LAR .EQ. 0 ) THEN
C                IAR = IARET(NUMBER)    OPTIM
C                LAR = LARET(NUMBER)
             END IF
             IF ( IEZOOM .NE. 2 .AND. IEZOOM.NE.4) THEN
                IAR = IARET(NUMBER)
                LAR = LARET(NUMBER)
             ELSE
                IAR = IARDEP(NUMBER)
                LAR = LARDEP(NUMBER)
             END IF
C            AFFICHAGE
             CALL TRNOGE(M,M(IAN2),M(IAN4),M(IAN5),IOPTRA,
     +               SHRINK,M(IAR),LAR,M(IACNB),NUMBER,RAPORT)
            ILEG = 4
            IEN  = 0
            CALL TRNOLE(M(IAN2),ILEG,IEN,LAR,RAPORT)
            ILEG = 3
            IF ( IEZOOM.NE.2 .AND. IEZOOM.NE.4 )
     +                  CALL TRNOLE(M(IAN2),ILEG,IEN,LAR,RAPORT)
            CALL SOFFIN(ITERM,IPAR,IELEG)
            CALL TRNOMA(IELEG,LONGTA(NUMBER))
            GO TO 69
          ELSE IF (NEWCHA .EQ. '9') THEN
            CALL HARDCP(0,0)
            GOTO 19
          ELSE
             IF ( ILANG .EQ. 1 ) THEN
                WRITE (IMPRIM,*) 'CHOICE NOT AVAILABLE     ! '
     +              ,ICHAR(NEWCHA),NEWCHA
             ELSE
                WRITE (IMPRIM,*) 'MAUVAIS CHOIX RECOMMENCEZ! '
     +              ,ICHAR(NEWCHA),NEWCHA
             END IF
             GOTO 19
          END IF
      ELSE
C        PAS D'ENTREES POSSIBLES SUR LE DEVICE
         IF ( ILANG .EQ. 1 ) THEN
            TEXTE = ' --  CONTINUE (YES-NO) ?  '
         ELSE
            TEXTE = ' --  CONTINUER (OUI-NON) ?'
         END IF
    9    WRITE (IMPRIM,*) TEXTE
         CALL LIBMAJ(OUINON)
         CALL REPONS(OUINON,ITEST,ISORT)
         IF ( ISORT ) GO TO 9
         IF ( ITEST ) THEN
            IPAS = 2
            CALL CLEAN
            RETURN
         END IF
      END IF
C     ******   FIN DES TRACES   ******
   11 IF ( IDIR .EQ. 0 ) CALL ENDDEV(ABS(ITERM))
C     ------   TUER LES TABLEAUX UTILISES :
      DO 20 I=1,NBRESD
         WRITE (OUINON,'(A3,I1)') 'AO0',I-1
         CALL TUER(OUINON,M)
         WRITE (OUINON,'(A3,I1)') 'XP0',I-1
         CALL TUER(OUINON,M)
         WRITE (OUINON,'(A3,I1)') 'AE0',I-1
         CALL TUER(OUINON,M)
   20 CONTINUE
      IF ( IDIR .EQ. 1 ) RETURN
      IPAS = 4
      END
