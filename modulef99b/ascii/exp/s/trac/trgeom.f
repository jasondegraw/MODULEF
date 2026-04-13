      SUBROUTINE TRGEOM(M,XM,DM,IPAS,NFGEOM,NIGEOM,NFB,NIB,IOPTRA,
     +                  SHRINK,RAPORT,NTAB4,NCAS,ISELFA,INDNOE,COORNO)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DESSIN D'UNE S.D. GEOM
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  IPAS : COMPTEUR DE PASSAGE ( 1 AU PREMIER APPEL )
C  M,NFGEOM,NIGEOM : SUPER TABLEAU ET S.D. MAILLAGE
C  IOPTRA : LES CHOIX POUR LE TRACE
C           IOPTRA(1)  : TRACE DU MAILLAGE INITIAL ( PEAU ) :
C                 0 : RIEN ( VERIFICATION )
C                 1 : ARETES AVEC ELIMINATION DES COPLANAIRES
C               - 1 : IDEM SANS ELIMINATION
C                 2 : ARETES VISIBLES ( IDEM ) ,     - 2 : IDEM ( IDEM )
C                 3 : ARETES NON VISIBLES ( IDEM ) , - 3 : IDEM ( IDEM )
C                 4 : PEAU SHRINKEE ,        5 : PEAU VUE SHRINKEE
C                 6 : PEAU NON VUE SHRINKEE , 7 : TOUS LES ELEMENTS
C                 8 : TOUS LES ELEMENTS SHRINKES
C           IOPTRA(2)  : TRACE DU MAILLAGE DEFORME (GEOM+RAPORT*B)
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
C  SHRINK : COEFFICIENT DE REDUCTION ( < 1. )
C  NFB,NIB,RAPORT,NTAB4,NCAS : S.D. SOLUTION, RAPPORT D'ECHELLE,
C                              TABLEAU B4, CAS DE CHARGE
C           CONANC  : = .TRUE. SI IL FAUT CONSTRUIRE LES ARETES NON
C                     COPLANAIRES (NOUVELLE S.D NOPO)
C           ISELFA  : ISELFA(1) = 0 ON DESSINNE TOUT LE MAILLAGE
C                               <>0 ON DESSINNE LES NFACES DE NUMEROS
C                                   COMPRISES DANS ISELFA(2:ISELFA(1))
C                     LA LIMITATION EST DE 1O NUMEROS
C           INDNOE   : > 0 NOMBRE DE NOEUDS
C                     0 NOEUDS ET POINTS COINCIDENT
C           COORNO  : COORDONNEES DES NOEUDS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE  E. SALTEL  INRIA 1986
C  ...................................................................
      DIMENSION M(*),IOPTRA(8),XM(*),NIGEOM(10),NFB(10),NIB(10)
      INTEGER PILE,IBUF(1)
      CHARACTER*8 DATE,DATES,KINFO*80,OUINON*4,TEXTE*30,CHAR4*4
      CHARACTER NEWCHA*1
      DIMENSION NZGEOM(25),NZB(16),POSIT(3),DIRECR(3),ISELFA(*),
     +            COORNO(*)
      DIMENSION OBSS(3),PVUU(3)
      DOUBLE PRECISION DM(*)
      LOGICAL FFAC,FACFRO,FACVIS,FLAG,SOFTCO,TRANSP,LTRAC,EXIST,EXISTM
     + ,TDIST,ALL,CONANC,LCUT,EXISTD,MIXT,REMPLI,TRACFL,LVIDE,ITEST,
     + ISORT,FCUR
      COMMON/TRAVA1/NTITRE(20),NDATE(2),NOMCRE(6),IFIL(5)
C     ******  COMMON POUR LE TRACE :
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDES
C     MEMOIRE DE LA CHAINE 'STRING' POUR DEFDEV
      COMMON/COMTRC/STRING
      CHARACTER*72 STRING
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XMIO(10),XMAO(10),
     +                      YMIO(10),YMAO(10),ZMIO(10),ZMAO(10)
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
      COMMON/ COMTRM /XMIM(10,5),XMAM(10,5),YMIM(10,5),YMAM(10,5),
     +                PILE(10),IDEP
      COMMON/ COMTGZ /IEZOOM,CUBE(2,3),PVUNEW(3),ALFZOO,BETZOO
      COMMON/ COMTRA /LONGTA(10),IARET(10),LARET(10),IARDEP(10),
     +                LARDEP(10),IAPO(10)
      COMMON/ COMTRG /IOPTVU(10,5),OBS(10,5,3),PVU(10,5,3),
     +                ALPHA(10,5),BETA(10,5),ANGVI(10,5),ANGEL(10,5),
     +                IVERTI(10,5),DMIN(10,5),DMAX(10,5)
C
  100 FORMAT(' %% ERREUR TRGEOM : B EN ACCES DIRECT NON PROGRAMME ')
  200 FORMAT(' %% ERROR TRGEOM : B IN DIRECT DIRECT  NOT POSSIBLE ')
C     FORMAT(' CONTINUER ?') VOIR A LA FIN ( TERMINAL IMPRIMANTE )

      include 'key_board.ins'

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
C        INIT DU DEVICE D'ENTREE SI CELA A UN SENS
         DO 1 I=1,10
C           ---   REPERER LES ARETES DEJA CONSRUITES :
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
C     ---  RESTITUER LA SD GEOM :
      NIVEAU = NIGEOM(NUMBER)
      CALL SDREST(M,'GEOM',NFGEOM,NIVEAU,NZGEOM,25,NCGEOM,ICGEOM)
      IAN0 = M(ICGEOM + 2 )
      IAN2 = M(ICGEOM + 8 )
      IAN3 = M(ICGEOM + 11 )
      IAN4 = M(ICGEOM + 14 )
      IAN5 = M(ICGEOM + 17 )
      IAN6 = M(ICGEOM + 20 )
      IAN7 = M(ICGEOM + 23 )
      DO 4 K=1,20
         NTITRE(K) = M( IAN0 + K - 1 )
    4 CONTINUE
      DO 5 K=1,6
         NOMCRE(K) = M( IAN0 + 21 + K )
    5 CONTINUE
C     ---  RESTITUER LA SD B SI BESOIN :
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
            IF ( ILANG .EQ. 0 ) WRITE (IMPRIM,100)
            IF ( ILANG .EQ. 1 ) WRITE (IMPRIM,200)
            STOP
         END IF
      ELSE
         IAB2 = 1
         IAB4 = 1
      END IF
C     ---   MIN ET MAX DE L'OBJET :
      CALL TRGEMM(M,M,NUMBER,M(IAN2),M(IAN6),IEB,NFBKK,M(IAB2),
     +               M(IAB4),M(IAB4),IACNB,NTAB4,NCAS,RAPORT)
C     ---   LES FENETRES :
      CALL TRNOFE(IELEG)
   18 CONTINUE
      CALL TRNOM3(IOPTRA,20.,20.)
C
      IF ( LONGTA(NUMBER) .EQ. -1 ) THEN
         DO 8 I=1,5
            DMIN(NUMBER,I)   = DMIN(NUMBER,1)
            DMAX(NUMBER,I)   = DMAX(NUMBER,1)
            IVERTI(NUMBER,I) = IVERTI(NUMBER,1)
            ALPHA(NUMBER,I)  = ALPHA(NUMBER,1)
            BETA(NUMBER,I)   = BETA(NUMBER,1)
            DO 8 J=1,3
               OBS(NUMBER,I,J) = OBS(NUMBER,1,J)
               PVU(NUMBER,I,J) = PVU(NUMBER,1,J)
    8    CONTINUE
         LONGTA(NUMBER) = 0
      END IF
C
    6 CONTINUE
   69 CONTINUE
C       -------   APPEL DE LA VISU :
      CALL TRGEGE(M,M(IAN2),M(IAN3),M(IAN4),IAN4,M(IAN5),IAN5,
     +            M(IAN6),M(IACNB),M(IAN7),IOPTRA,SHRINK,RAPORT,
     +            ISELFA,INDNOE,COORNO)
      NDES = NDES + 1
C     ---   MENU :
      IEN  = 0
      ILEG = 3
      CALL TRNOL3(M(IAN2),ILEG,IEN,LAR,IOPTRA,RAPORT)
      IEZOOM = 0
      ISAVZ=IEZOOM
      CALL DSPLAY(0)
      IF ( IDIR .EQ. 2 ) GO TO 11
   19 CONTINUE
C     SI LE DEVICE A DES ENTREES
      IMA = PILE(NUMBER)
      IF(FCUR)THEN
          OBSS(1) = OBS(NUMBER,IMA,1)
          OBSS(2) = OBS(NUMBER,IMA,2)
          OBSS(3) = OBS(NUMBER,IMA,3)
          PVUU(1) = PVU(NUMBER,IMA,1)
          PVUU(2) = PVU(NUMBER,IMA,2)
          PVUU(3) = PVU(NUMBER,IMA,3)
          IVERT = IVERTI(NUMBER,IMA)
          ALFA = ALPHA(NUMBER,IMA)
          BET  = BETA(NUMBER,IMA)
          CALL MSQCLA(OBSS,PVUU,IVERT,ALFA,BET,X,Y,NEWCHA)
C         !!!  VOIR REMARQUE DANS TRNOPO   !!!
          IF ( NEWCHA .EQ. '?' ) THEN
             CALL TRMENU('TRNOXX 3D ',IOPTRA(2))
             GO TO 19
          ELSE IF ( NEWCHA .EQ. '0' ) THEN
C            --- FINIR   --------------------------------------------
             GO TO 11
          ELSE IF ( NEWCHA .EQ. '1' ) THEN
C            --- NOUVEAU TRACE   ------------------------------------
             IPAS   = 2
             IEZOOM = 0
             RETURN
          ELSE IF ( NEWCHA .EQ. '2' ) THEN
C            --- VUE SUIVANTE (PUSH)   ------------------------------
             PILE(NUMBER) = PILE(NUMBER) + 1
             IF ( PILE(NUMBER) .GE. 6 ) THEN
                PILE(NUMBER) = 1
             END IF
             CALL CLEAN
             GOTO 6
          ELSE IF ( NEWCHA .EQ. '3' ) THEN
C            --- VUE PRECEDANTE (PULL)   ----------------------------
             PILE(NUMBER) = PILE(NUMBER) - 1
             IF ( PILE(NUMBER) .LE. 0 ) THEN
                PILE(NUMBER) = 5
             END IF
             CALL CLEAN
             GOTO 6
          ELSE IF ( NEWCHA .EQ. '4'.OR. NEWCHA.EQ.REDRAW  ) THEN
C            --- RAFRAICHIR   ---------------------------------------
             NDES = NDES - 1
             CALL CLEAN
             GOTO 69
          ELSE IF ( NEWCHA .EQ. '5' ) THEN
C            --- ZOOM +   -------------------------------------------
             IEZOOM = 1
             PVUNEW(1) = PVUU(1)
             PVUNEW(2) = PVUU(2)
             PVUNEW(3) = PVUU(3)
             ALFZOO = ALFA
             BETZOO = BET
             CALL CLEAN
             GOTO 18
          ELSE IF ( NEWCHA .EQ. '6' ) THEN
C            --- SECTION ( DE D1 A D2 )   ---------------------------
             IMA = PILE(NUMBER)
             WRITE (IMPRIM,*) ' D1 : ',DMIN(NUMBER,IMA),
     +                        ' D2 : ',DMAX(NUMBER,IMA)
             WRITE (IMPRIM,*) ' SECTION 1 , D1 ? '
             WRITE (IMPRIM,*) ' SECTION 2 , D2 ? '
             CALL LIBRSP(D1)
             CALL LIBRSP(D2)
             IMA1 = IMA + 1
             IF ( IMA1 .GE. 6 ) IMA1 = 1
             DMIN(NUMBER,IMA1) = MIN(D1,D2)
             DMAX(NUMBER,IMA1) = MAX(D1,D2)
             IEZOOM = 2
             CALL CLEAN
             GOTO 18
          ELSE IF ( NEWCHA .EQ. '8' ) THEN
C            --- SOFT COPY   ---------------------------------------
C            SAUVETAGE DU CONTEXTE....
             CALL TRSAUV
             CALL DEBSFT(ITERM,IPAR,IPAR(7),STRING)
C            NOUVEAU CONTEXTE
C            INQUIRE SI EFFACEMENT SELECTIF
             CALL INQFAC(FFAC)
C            INQUIRE SI INPUT SUR CE DEVICE
             CALL INQCUR(FCUR)
C            INITIALISATION DES INDICES DES COULEURS
             CALL INICOL
             CALL CLIP(.TRUE.)
C            CAS DU SOFT COPY =10
             IEZOOM = 10
             PILE(NUMBER) = PILE(NUMBER) - 1
             IF ( PILE(NUMBER) .LE. 0 ) PILE(NUMBER) = 1
             CALL TRNOFE(IELEG)
             CALL TRNOM3(IOPTRA,20.,20.)
C            AFFICHAGE
             CALL TRGEGE(M,M(IAN2),M(IAN3),M(IAN4),IAN4,M(IAN5),IAN5,
     +           M(IAN6),M(IACNB),M(IAN7),IOPTRA,SHRINK,RAPORT,ISELFA,
     +           INDNOE,COORNO)
             ILEG = 4
             IEN  = 0
             CALL TRNOL3(M(IAN2),ILEG,IEN,LAR,IOPTRA,RAPORT)
             ILEG = 3
             CALL TRNOL3(M(IAN2),ILEG,IEN,LAR,IOPTRA,RAPORT)
             IEZOOM = 0
             CALL DSPLAY(0)
C            RESTAURATION DU CONTEXTE DE DEPART
             CALL FINSFT(ITERM,IPAR,IPAR(7),STRING)
             CALL TRREST
C            INQUIRE SI EFFACEMENT SELECTIF
             CALL INQFAC(FFAC)
C            INQUIRE SI INPUT SUR CE DEVICE
             CALL INQCUR(FCUR)
C            INITIALISATION DES INDICES DES COULEURS
             CALL INICOL
             CALL CLIP(.TRUE.)
             IEZOOM=ISAVZ
             IEZOOM=10
             PILE(NUMBER) = PILE(NUMBER) - 1
             IF ( PILE(NUMBER) .LE. 0 ) PILE(NUMBER) = 1
             CALL TRNOFE(IELEG)
             CALL TRNOM3(IOPTRA,20.,20.)
             GO TO 6
          ELSE IF (NEWCHA .EQ. '9') THEN
C          HARDCOPY DE L'ECRAN
           CALL HARDCP(0,0)
           CALL BIP(1)
            GOTO 19
          ELSE
C            --- MOUVEMENTS   ---------------------------------------
             IER = 1
             IF ( ILANG.EQ.1 ) THEN
                IF ( NEWCHA .EQ. '?' ) THEN
                   WRITE (IMPRIM,*) ' RIGHT LEFT UP DOWN CLOSE FAR '
                ELSE IF ( NEWCHA .EQ. 'R' ) THEN
                   IEZOOM = 3
                   IER = 0
                ELSE IF ( NEWCHA .EQ. 'L' ) THEN
                   IEZOOM = 4
                   IER = 0
                ELSE IF ( NEWCHA .EQ. 'U' ) THEN
                   IEZOOM = 5
                   IER = 0
                ELSE IF ( NEWCHA .EQ. 'D' ) THEN
                   IEZOOM = 6
                   IER = 0
                ELSE IF ( NEWCHA .EQ. '+' ) THEN
                   IEZOOM = 7
                   IER = 0
                ELSE IF ( NEWCHA .EQ. '-' ) THEN
                   IEZOOM = 8
                   IER = 0
                END IF
             ELSE
                IF ( NEWCHA .EQ. '?' ) THEN
                   WRITE (IMPRIM,*) ' DROITE GAUCHE HAUT BAS PRES LOIN '
                ELSE IF ( NEWCHA .EQ. 'D' ) THEN
                   IEZOOM = 3
                   IER = 0
                ELSE IF ( NEWCHA .EQ. 'G' ) THEN
                   IEZOOM = 4
                   IER = 0
                ELSE IF ( NEWCHA .EQ. 'H' ) THEN
                   IEZOOM = 5
                   IER = 0
                ELSE IF ( NEWCHA .EQ. 'B' ) THEN
                   IEZOOM = 6
                   IER = 0
                ELSE IF ( NEWCHA .EQ. '+' ) THEN
                   IEZOOM = 7
                   IER = 0
                ELSE IF ( NEWCHA .EQ. '-' ) THEN
                   IEZOOM = 8
                   IER = 0
                END IF
             END IF
             IF ( IER .EQ. 0 ) THEN
                CALL CLEAN
                GO TO 18
             ELSE
                IF ( ILANG .EQ. 1 ) THEN
                  WRITE (IMPRIM,*) 'NOT AVAILABLE CHOICE     ! '
     +              ,ICHAR(NEWCHA),NEWCHA
                ELSE
                  WRITE (IMPRIM,*) 'MAUVAIS CHOIX RECOMMENCEZ! '
     +              ,ICHAR(NEWCHA),NEWCHA
                END IF
                GOTO 19
             END IF
          END IF
      ELSE
C        PAS D'ENTREES SUR LE DEVICE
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
      DO 21 I=1,NBRESD
         WRITE (OUINON,'(A3,I1)') 'AR3',I-1
         CALL TUER(OUINON,M)
         WRITE (OUINON,'(A3,I1)') 'AF3',I-1
         CALL TUER(OUINON,M)
   21 CONTINUE
      IF ( IDIR .EQ. 1 ) RETURN
      IPAS = 4
      END
