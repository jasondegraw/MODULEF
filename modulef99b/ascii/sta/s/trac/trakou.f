      SUBROUTINE TRAKOU(M,XM,DM,IVX,IVY,NBRCOU,NP1,NP2,IPAS,INTERV)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DESSIN D'UNE OU DE PLUSIEURS COURBES
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  INTERV   :SI >0, TOUS LES INTERV INTERVALLES ON LEVE LA PLUME 
C   ET ON PASSE AU POINT SUIVANT
C  INTERV   :SI <0 ON PREND UN POINT TOUT LES |INTERV| POINTS
C  IPAS : COMPTEUR DE PASSAGE ( 1 AU PREMIER APPEL )
C  M    : SUPER TABLEAU
C  IOPTRA : LES CHOIX POUR LE TRACE
C       IOPTRA(1)  : TRAITS (0) OU SYMBOLES ( 1 2 3 .. )
C       IOPTRA(2)  : FACTEUR D'EPAISSEUR ( 1 2 ... )
C       IOPTRA(3)  : LEGENDES AXE ( OUI = 1  , NON = 0 )
C       IOPTRA(4)  : LEGENDES COURBES ( OUI = 1  , NON = 0 )
C       IOPTRA(5)  : LINEAIRE (0) , LOG EN X (1) , EN Y (2) , X ET Y (3)
C       IOPTRA(6)  : GRADUATION DES AXES ( XX )
C       IOPTRA(7:8): POUR UNIFORMITE AVEC LES AUTRES MODULES GRAPHIQUES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE  E. SALTEL  INRIA 1986
C  ...................................................................
      DIMENSION M(*),IOPTRA(8),XM(*)
      INTEGER PILE,IBUF(1)
      INTEGER IVX(NBRCOU),IVY(NBRCOU),NP1(NBRCOU),NP2(NBRCOU)
      CHARACTER*8 DATE,DATES,KINFO*80,OUINON*4,TEXTE*30,CHAR4*4
      CHARACTER*1 NEWCHA,CAR
      DIMENSION POSIT(3),DIRECR(3)
      DOUBLE PRECISION DM(*)
      LOGICAL ITEST,ISORT
      COMMON/TRAVA1/NTITRE(20),NDATE(2),NOMCRE(6),IFIL(5)
C     ******  COMMON POUR LE TRACE :
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDES
      COMMON/ CTRQNO /NUMXX(52),IOPTRA,NFICBE
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XMIO(10),XMAO(10),
     +                      YMIO(10),YMAO(10),ZMIO(10),ZMAO(10)
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
      COMMON/ COMTRM /XMIM(10,5),XMAM(10,5),YMIM(10,5),YMAM(10,5),
     +                PILE(10),IDEP
      COMMON/ COMTRZ /IEZOOM,XMIZ(10),XMAZ(10),YMIZ(10),YMAZ(10)
      COMMON/ COMTRA /LONGTA(10),IARET(10),LARET(10),IARDEP(10),
     +                LARDEP(10),IAPO(10)
C

      include 'key_board.ins'

C     FORMAT(' CONTINUER ?') VOIR A LA FIN ( TERMINAL IMPRIMANTE )
      LOGICAL FFAC,FCUR
      TEXTE  = ' '
      IMPRIM = IINFO('IMPRIMANTE')
      ILANG  = IINFO('LANGUE')
      IDIR   = 0
      IF (IPAS .LT. 0) THEN
        IF ( IPAS .EQ. -1 ) THEN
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
C           ---   REPERER LES COURBES DEJA TRAITE :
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
C        ---   LES FENETRES :
         CALL TRNOFE(IELEG)
   18    CONTINUE
C        ---   LES MASQUES :
         CALL TRACMA(IELEG,IOPTRA)
C
         IF ( LONGTA(NUMBER) .EQ. - 1 ) THEN
C           REMPLISSAGE AUTOMATIQUE DE LA PILE DE L'OBJET NUMBER
            DO 7 KK=1,5
              XMIM(NUMBER,KK)=XMIM(NUMBER,PILE(NUMBER))
              XMAM(NUMBER,KK)=XMAM(NUMBER,PILE(NUMBER))
              YMIM(NUMBER,KK)=YMIM(NUMBER,PILE(NUMBER))
              YMAM(NUMBER,KK)=YMAM(NUMBER,PILE(NUMBER))
              XMIZ(KK) = XMIZ(PILE(NUMBER))
              XMAZ(KK) = XMAZ(PILE(NUMBER))
              YMIZ(KK) = YMIZ(PILE(NUMBER))
              YMAZ(KK) = YMAZ(PILE(NUMBER))
    7       CONTINUE
            LONGTA(NUMBER) = 10
         END IF
   69    CONTINUE
         J = 1
    6    CONTINUE
         CALL TRACGE(M,NUMBER,IOPTRA,M(IVX(J)),M(IVY(J)),NP1(J),NP2(J),
     +               J,NBRCOU,INTERV)
         IF ( J .LT. NBRCOU ) THEN
            J = J + 1
            GO TO 6
         END IF
         NDES = NDES + 1
C     ---   MENU :
      ILEG = 3
      IF ( IEZOOM.NE.2 .AND. IEZOOM.NE.4 )
     +                  CALL TRACLE(IOPTRA,ILEG,NBRCOU)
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
             CALL TRMENU('TRACXX CO ',IOPTRA(2)) 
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
             GOTO 69
          ELSE IF ( NEWCHA .EQ. '3' ) THEN
C            ---  VUE PRECEDANTE (PULL)  ----------------------------
C             NEW = 3
             PILE(NUMBER) = PILE(NUMBER) - 1
             IF ( PILE(NUMBER) .LE. 0 ) THEN
                PILE(NUMBER) = 5
             END IF
             CALL CLEAN
             GOTO 69
          ELSE IF ( NEWCHA .EQ. '4' .OR. NEWCHA.EQ.REDRAW) THEN
C            --- RAFRAICHIR   ---------------------------------------
C             NEW = 4
             NDES = NDES - 1
             CALL CLEAN
             GOTO 69
          ELSEIF(NEWCHA.EQ.RESIZE)THEN
             GOTO 19
          ELSE IF ( NEWCHA .EQ. '5' ) THEN
C            ---   ZOOM +    ----------------------------------------
C             NEW = 5
             IEZOOM = 1
C            CALL GETXY(X1,Y1)
C            CALL GETXY(X2,Y2)
             CALL GETXYC(X2,Y2,CAR)
C            ------   ECHELLE LINEAIRE OU LOG10   ---
             IF ( IOPTRA(5) .EQ. 1 ) THEN
                X1 = 10.**X1
                X2 = 10.**X2
             ELSE IF ( IOPTRA(5) .EQ. 2 ) THEN
                Y1 = 10.**Y1
                Y2 = 10.**Y2
             ELSE IF ( IOPTRA(5) .EQ. 3 ) THEN
                X1 = 10.**X1
                X2 = 10.**X2
                Y1 = 10.**Y1
                Y2 = 10.**Y2
             END IF
             XMIZ(6) = MIN( X1,X2 )
             YMIZ(6) = MIN( Y1,Y2 )
             XMAZ(6) = MAX( X1,X2 )
             YMAZ(6) = MAX( Y1,Y2 )
             CALL CLEAN
             GOTO 18
          ELSE IF ( NEWCHA .EQ. '6' ) THEN
C            ---   ZOOM -   -----------------------------------------
C             NEW = 6
             IEZOOM = 1
C            CALL GETXY(X1,Y1)
C            CALL GETXY(X2,Y2)
             CALL GETXYC(X2,Y2,CAR)
             XMID = MIN( X1,X2 )
             YMID = MIN( Y1,Y2 )
             XMAD = MAX( X1,X2 )
             YMAD = MAX( Y1,Y2 )
             XMI = XMIM(NUMBER,IMA)
             YMI = YMIM(NUMBER,IMA)
             XMA = XMAM(NUMBER,IMA)
             YMA = YMAM(NUMBER,IMA)
             CALL ZOMTRN(XMID,YMID,XMAD,YMAD,XMI,YMI,XMA,YMA)
C            ------   ECHELLE LINEAIRE OU LOG10   ---
             IF ( IOPTRA(5) .EQ. 1 ) THEN
                XMI = 10.**XMI
                XMA = 10.**XMA
             ELSE IF ( IOPTRA(5) .EQ. 2 ) THEN
                YMI = 10.**YMI
                YMA = 10.**YMA
             ELSE IF ( IOPTRA(5) .EQ. 3 ) THEN
                XMI = 10.**XMI
                XMA = 10.**XMA
                YMI = 10.**YMI
                YMA = 10.**YMA
             END IF
             XMIZ(6) = MIN( XMI,XMA )
             XMAZ(6) = MAX( XMA,XMI )
             YMIZ(6) = MIN( YMI,YMA )
             YMAZ(6) = MAX( YMI,YMA )
             CALL CLEAN
             GOTO 18
          ELSE IF ( NEWCHA .EQ. '8' ) THEN
C            --- SOFT COPY   ---------------------------------------
C             NEW = 8
C            SAUVETAGE DU CONTEXTE
             CALL SOFOPE(ITERM,IPAR,IELEG)
             IEZOOM=ISAVZ
             CALL TRACMA(IELEG,IOPTRA)
C            AFFICHAGE
             J = 1
   77        CONTINUE
             CALL TRACGE(M,NUMBER,IOPTRA,M(IVX(J)),M(IVY(J)),NP1(J),
     +                   NP2(J),J,NBRCOU,INTERV)
             IF ( J .LT. NBRCOU ) THEN
                 J = J + 1
                 GO TO 77
             END IF
            ILEG = 3
            IF ( IEZOOM.NE.2 .AND. IEZOOM.NE.4 )
     +                  CALL TRACLE(IOPTRA,ILEG,NBRCOU)
            PILE(NUMBER) = PILE(NUMBER) - 1
            IF ( PILE(NUMBER) .LE. 0 ) PILE(NUMBER) = 1
            CALL SOFFIN(ITERM,IPAR,IELEG)
            IEZOOM=ISAVZ
            CALL TRACMA(IELEG,IOPTRA)
            PILE(NUMBER) = PILE(NUMBER) - 1
            IF ( PILE(NUMBER) .LE. 0 ) PILE(NUMBER) = 1
            GO TO 69
          ELSE IF (NEWCHA .EQ. '9') THEN
C           HARDCOPY DE L'ECRAN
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
   11 IF ( IDIR .EQ. 0 ) CALL ENDDEV(ABS(ITERM))
C     ------   TUER LES TABLEAUX UTILISES :
C      DO 20 I=1,NBRESD
C   20 CONTINUE
      IF ( IDIR .EQ. 1 ) RETURN
      IPAS = 4
      END
