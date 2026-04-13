      SUBROUTINE ISOPIE(M,XM,DM,IPAS,NFNOPO,NINOPO,NFB,NIB,IOPTRA,VALEUR
     +                  ,NCAS,SPECTR,VALIMP,COLIMP)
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
C           IOPTRA(2)  : 0 PAS DE TRACER
C                         1 TRACE DES ISOVALEURS CAS QUELCONQUE OU
C                          PRESSION (MINIMALE) CAS PIEZOMETRIE
C                        2 TRACE DES HAUTEURS PIEZOMETRIQUES (MINIMALE)
C                        3 TRACE DE LA SOLUTION MAXIMAL DE LA PRESSION
C                        4 HAUTEUR PIEZOMETRIQUE MAXIMALE
C           IOPTRA(3)  : TRACE DES NUMEROS
C                    0 : PAS DE NUMEROS
C                    1 : ELEMENTS             , 2 : POINTS
C                    3 : NOEUDS               , 4 : NOEUDS REFERENCES
C                    5 : SOUS-DOMAINE         , 6 : TOUTES REFERENCES
C                    7 : REFERENCES POINTS    , 8 : REFERENCES ARETES
C                    9 : REFERENCES FACES
C           IOPTRA(4)  : SELECTION DES NUMEROS DE REFERENCES OU S-D
C                    0 : TOUS LES NUMEROS
C                    N : LE NUMERO N SEULEMENT
C           IOPTRA(5)  : TYPE DE TRAIT POUR LE MAILLAGE INITIAL
C           IOPTRA(6)  : IDEM POUR LE DEFORME
C  NFB,NIB,NCAS : S.D. SOLUTION, CAS DE CHARGE
C      IOPTRA(8)  : OPTION POUR LE TRACE DES ISO
C                   = 0 ON TRACE AU TRAIT EN COULEUR SI POSSIBLE
C                   = -1 ON TRACE AU TRAIT EN COULEUR NON FOND
C                   =  1 ON REMPLI SI POSSIBLE (I.E NOMBRE DE COULEURS >
C  SPECTR : CHOIX DU SPECTRE DE COULEURS POUR LES ISOVALEURS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :  B . MULLER PL. GEORGE  E. SALTEL  INRIA 1987
C  ...................................................................
      DIMENSION M(*),IOPTRA(8),XM(*),NINOPO(10),NFB(10),NIB(10),
     +                VALIMP(10)
      INTEGER PILE,SPECTR,COLIMP(0:10),FLENBR
      CHARACTER*8 DATE,DATES,KINFO*80,OUINON*4,TEXTE*30
      CHARACTER NEWCHA*1
      DIMENSION NZNOPO(19),NZB(16),NELE(7),VALEUR(*)
      DOUBLE PRECISION DM(*)
      LOGICAL ITEST,ISORT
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
      COMMON/ COMCHA /IELEM,LINDIC,IEQUI,NEQUI,NDSMT,NDT,NTAB4,IFLEC,
     +                VALMIN,VALMAX,SHRINK,RAPORT,FLECHE,VMIN,VMAX
      COMMON/ MANFLE / COOFLE(6,100),FLENBR

      include 'key_board.ins'

C
  100 FORMAT(' %% ERREUR ISOPIE : B EN ACCES DIRECT NON PROGRAMME ')
  200 FORMAT(' %% ERROR ISOPIE : B IN DIRECT ACCES  NOT POSSIBLE ')
  410 FORMAT(' >> DERNIERE VALEUR ANNULEE .')
  411 FORMAT(' >> LAST VALUE CANCELED.')
  420 FORMAT(' >> ANNULATION DES VALEURS MANUELLES . ')
  421 FORMAT(' >> MANUAL VALUES CANCELED.')
  899 FORMAT(' ** ERREUR ISOPIE : LA SOFTCOPIE N''A PAS ETE FAITE')
  900 FORMAT(' ** ERROR ISOPIE  : CAN''T DO THE SOFTCOPIE')
      LOGICAL FCUR
      TEXTE  = ' '
      FLENBR = 0
      IMPRIM = IINFO('IMPRIMANTE')
      ILANG  = IINFO('LANGUE')
      IDIR   = 0
      IF ( IPAS .LT. 0 ) THEN
       IF (IPAS .EQ. -1) THEN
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
    4 CONTINUE
      DO 5 K=1,6
         NOMCRE(K) = M( IAN0 + 21 + K )
    5 CONTINUE
C        ---  RESTITUER LA SD B SI BESOIN :
      IEB = 0
      NFBKK = 0
      IF ( IOPTRA(2) .NE. 0 ) THEN
         IEB = IOPTRA(2)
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
      CALL ISOPMM(M,M,NUMBER,M(IAN2),M(IAN4),M(IAN5),IEB,NFBKK,
     +         M(IAB2),M(IAB4),M(IAB4),IACNB,NCAS)
C
C        INITIALISATION DES VRAIES MASQUES
C
         CALL REMPMA(LONGTA(NUMBER),IPAS)
C        ---   LES FENETRES :
      CALL TRNOFE(IELEG)
   18 CONTINUE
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
            CALL READRE(1,OUINON,IAD,NP,M,NRET)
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
         IF (IOPTRA(2) .GT. 0 .AND. IEQUI .EQ. 3) VALRES = VALEUR(2)
         CALL ISOPGE(M,M(IAN2),M(IAN4),M(IAN5),IOPTRA,M(IAR),LAR,
     +                 M(IACNB),VALEUR,NUMBER,SPECTR,VALIMP,COLIMP)
         IF (SPECTR .EQ. -1000) THEN
             SPECTR = 1
             RETURN
         ENDIF
         IOPTRA(1) = IOPTR1
         IOPTRA(3) = IOPTR3
C     ---   MENU :
      IEN  = 0
      ILEG = 3
      IF ( IEZOOM.NE.2 .AND. IEZOOM.NE.4 )
     +                 CALL ISOPLE(IOPTRA,M(IAN2),M,VALEUR,ILEG,IEN)
      ISAVZ=IEZOOM
      IEZOOM = 0
      CALL DSPLAY(0)
      IF (IOPTRA(2) .GT.0 .AND. IEQUI .EQ. 3) VALEUR(2) = VALRES
   19 CONTINUE
      IF ( IDIR .EQ. 2 ) GO TO 11
      IF(FCUR)THEN
C         ENTREES POSSIBLES SUR LE DEVICE
          IMA = PILE(NUMBER)
C         !!!  SI GETXYC NE MARCHE PAS ( PAS DE SOURIS ) :
C              UTILISER NEW A LA PLACE DE NEWCHA       !!!
          CALL GETXYC(X1,Y1,NEWCHA)
          IF ( NEWCHA .EQ. '0' ) THEN
C            --- FINIR  ---------------------------------------------
             GO TO 11
          ELSE IF ( NEWCHA .EQ. '1' ) THEN
C            --- NOUVEAU TRACE   ------------------------------------
             IPAS   = 2
             IEZOOM = 0
             RETURN
          ELSE IF ( NEWCHA .EQ. '2' ) THEN
C            --- VUE SUIVANTE (PUSH)  -------------------------------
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
             PILE(NUMBER) = PILE(NUMBER) - 1
             IF ( PILE(NUMBER) .LE. 0 ) THEN
                PILE(NUMBER) = 5
             END IF
             CALL CLEAN
             IAR = IARET(NUMBER)
             LAR = LARET(NUMBER)
             GOTO 6
          ELSE IF ( NEWCHA .EQ. '4' .OR. NEWCHA.EQ.REDRAW ) THEN
C            --- RAFRAICHIR   ---------------------------------------
             CALL CLEAN
             GOTO 69
          ELSEIF(NEWCHA.EQ.RESIZE)THEN
             GOTO 19
          ELSE IF ( NEWCHA .EQ. '5' ) THEN
C            ---   ZOOM +    ----------------------------------------
             CALL ZOOMPL(X1,Y1,1)
             GOTO 18
          ELSE IF ( NEWCHA .EQ. 'M' ) THEN
C            ---   ZOOM + MANUELLE   --------------------------------
             CALL ZOOMPL(X1,Y1,0)
C             NEW = 5   OPTIMISEUR
             GOTO 18
          ELSE IF ( NEWCHA .EQ. '6' ) THEN
C            ---   ZOOM -   -----------------------------------------
             CALL ZOOMMO(X1,Y1,IMA)
             GOTO 18
          ELSE IF ( NEWCHA .EQ. '7'.OR. NEWCHA .EQ. 'S' .OR.
     +         NEWCHA .EQ. 'F' .OR. NEWCHA .EQ. 'X') THEN
C               ---   VALEUR D'UNE ISOVALEUR   -----------------------
                 CALL ISOPVA(X1,Y1,M(IAN2),M(IAN5),M(IAN4),
     +                      M(IACNB),VALEUR,NEQUI,IER,IOPTRA(2),NEWCHA)
                GO TO 19
         ELSE IF (NEWCHA .EQ. 'A') THEN
C            --- ANNULATION DU DERNIER POINTAGE MANUEL--------------
             FLENBR = MAX( 0 , FLENBR-1 )
             IF ( ILANG .EQ. 1 ) THEN
                WRITE (IMPRIM,411)
             ELSE
                WRITE (IMPRIM,410)
             ENDIF
             GOTO 19
          ELSE IF ( NEWCHA .EQ. 'Z' ) THEN
C            --- ANNULATION DES POINTAGES MANUELS------------------
             FLENBR = 0
             IF ( ILANG .EQ. 1 ) THEN
                WRITE (IMPRIM,421)
             ELSE
                WRITE (IMPRIM,420)
             ENDIF
             GOTO 19
          ELSE IF ( NEWCHA .EQ. '8' ) THEN
C            --- SOFT COPY   ---------------------------------------
C            SAUVETAGE DU CONTEXTE
             IEZOOM = ISAVZ
             CALL SOFOPE(ITERM,IPAR,IELEG)
             CALL TRNOMA(IELEG,LONGTA(NUMBER))
             IF ( LAR .EQ. 0 ) THEN
C                IAR = IARET(NUMBER)    OPTIMISEUR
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
             CALL ISOPGE(M,M(IAN2),M(IAN4),M(IAN5),IOPTRA,M(IAR),LAR,
     +                 M(IACNB),VALEUR,NUMBER,SPECTR,VALIMP,COLIMP)
             IF (SPECTR .EQ. -1000) THEN
                 SPECTR = 1
                 IF (ILANG .EQ. 0) THEN
                  WRITE(IMPRIM,899)
                 ELSE
                  WRITE(IMPRIM,900)
                 ENDIF
                 GOTO 898
             ENDIF
            ILEG = 4
            IEN  = 0
             CALL ISOPLE(IOPTRA,M(IAN2),M,VALEUR,ILEG,IEN)
            ILEG = 3
            IF ( IEZOOM.NE.2 .AND. IEZOOM.NE.4 )
     +         CALL ISOPLE(IOPTRA,M(IAN2),M,VALEUR,ILEG,IEN)
  898       CALL SOFFIN(ITERM,IPAR,IELEG)
            CALL TRNOMA(IELEG,LONGTA(NUMBER))
            IF (IOPTRA(2) .EQ.2 .AND. IEQUI .EQ. 3) VALEUR(2) = VALRES
            GO TO 69
          ELSE IF (NEWCHA .EQ. '9') THEN
C            HARDCOPY DE L'ECRAN
             CALL HARDCP(0,0)
             CALL BIP(1)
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
   11 IF ( IDIR .EQ. 0) CALL ENDDEV(ABS(ITERM))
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
