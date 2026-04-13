      SUBROUTINE TRMC3G (M,XM,DM,IPAS,NFMAIL,NIMAIL,NFCOOR,NICOOR,
     +NFB,NIB,IOPTRA,VALEUR,INDIC,ICMG,IB,SPECTR,COLIMP,
     +VALIMP,ISELFA)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DESSIN D'UN MAILLAGE 3D AVEC UN CHAMP
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  IPAS : COMPTEUR DE PASSAGE ( 1 AU PREMIER APPEL )
C  M,NFMAIL,NIMAIL,NFCOOR,NICOOR : SUPER TABLEAU ET S.D. MAILLAGE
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
C           IOPTRA(2)  : OPTION DE TRACE (CODAGE DIZAINE-UNITE POUR
C                                         DEFORMES ET ISOVALEURS)
C                 1X: MAILLAGE ET DEFORMES ( X : OPTION DE TRACE DU
C                              MAILLAGE DEFORME SUIVANT IOPTRA(1) )
C                 20: ISOVALEURS SUR LA SURFACE EXTERNE DU MAILLAGE
C                 21: SURFACE ISOVALEUR A L'INTERIEUR DU MAILLAGE
C                 3 : MAILLAGE ET VITESSES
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
C           IOPTRA(6)  : IDEM POUR LE DEFORME,ISOVALEUR
C           IOPTRA(7)  :OPTION POUR LE MARQUAGE DES ISOVALEURS
C           IOPTRA(8)  :OPTION DEREMPLISSAGE DES ISOVALEURS
C  VALEUR() :TABLEAU DES VALEURS DES ISOVALEURS
C  INDIC    :OPTION POUR LE CHOIX DES ISOVALEURS
C  ICMG     : .TRUE. SI IL FAUT CONSTRUIRE GEOM
C  IB       : .TRUE. SI IL FAUT RECHARGER LA SOLUTION
C  SPECTR   : CHOIX DE SPECTRE DE COULEUR POUR LES ISOVALEURS
C  COLIMP   : COULEURS ASSOCIEES AUX VALEURS IMPOSEES
C  VALIMP   : VALEUR DES COULEURS PRECEDENTES ( CAS DES ISOVALEURS )
C  ISELFA   : ISELFA(1) = 0 ON DESSINNE TOUT LE MAILLAGE
C                               <>0 ON DESSINNE LES NFACES DE NUMEROS
C                                   COMPRISES DANS ISELFA(2:ISELFA(1))
C                     LA LIMITATION EST DE 1O NUMEROS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE  E. SALTEL  A.GOLGOLAB  INRIA 1987
C  PROGRAMMEUR : TECHSONIC           TEL : 93 74 66 58
C  ...................................................................
      PARAMETER (NCOUP=7)
      DIMENSION M(*),IOPTRA(8),XM(*),NIMAIL(10),NFB(10),NIB(10),
     +      VALEUR(*),IAMAIL(22),IACOOR(5),NICOOR(10)
      DIMENSION NZMAIL(67),NZCOOR(16),NZB(16),NZGEOM(25),POSIT(3),
     +      NZTYNO(25),DIRECR(3),INDIC(*),VALIMP(*),A(0:4)
      INTEGER PILE,IBUF(1),SPECTR,COLIMP(0:10),FLENBR
      CHARACTER*8 DATE,DATES,KINFO*80,OUINON*4,TEXTE*30,CHAR4*4
      CHARACTER NEWCHA*1
      DIMENSION OBSS(3),PVUU(3),ISELFA(*)
      DOUBLE PRECISION DM(*)
      LOGICAL ITEST,ISORT,FFAC,FCUR,LCOPNP,SOFTCO,ICMG,IB,LSHRNK,EXIST,
     + EXISTM,ROTVS(5),ROTVP(5),CONANC,LCUT,EXISTD,MIXT,REMPLI,TRACFL,
     + LVIDE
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
      COMMON/ COMCHA /IELEM,LINDIC,IEQUI,NEQUI,NDSMT,NDT,NTAB4,IFLEC,
     +                VALMIN,VALMAX,SHRINK,RAPORT,FLECHE,VMIN,VMAX
       COMMON/ COMVI1 / INAF2,INAFI,IIMAIL,IALITY,IALIPO,IACNB,IALACU,
     + IACUTA,NAC,INAFF,IOPPRE,IACONO
      COMMON/ COMLOG / EXIST,EXISTM,EXISTD,CONANC,LCUT,MIXT,SOFTCO,
     +REMPLI,TRACFL,IVIDE(10)
      COMMON/ MANFLE / COOFLE(6,100),FLENBR
C

      include 'key_board.ins'

C
      TEXTE  = ' '
      IMPRIM = IINFO('IMPRIMANTE')
      ILANG  = IINFO('LANGUE')
      IDIR   = 0
      A(0) = 0
      FLENBR = 0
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
      DO 666 I=1,5
         ROTVS(I) = .TRUE.
         ROTVP(I) = .TRUE.
  666 CONTINUE
C     ---   RECUPERATION DE LA DATE DU JOUR :
      DATES = KINFO('DATE')
      DATE = DATES(5:6)//'/'//DATES(3:4)//'/'//DATES(1:2)
      DO 2 K=1,2
         K1 = 4 * ( K - 1 ) + 1
         K2 = 4 * K
         NDATE(K) = ICHAR4( DATE(K1:K2) )
    2 CONTINUE
    3 CONTINUE
C        ---  RESTITUER LA SD MAIL :
         NIVM = NIMAIL(NUMBER)
         CALL SDREST(M,'MAIL',NFMAIL,NIVM,NZMAIL,67,NCMAIL,ICMAIL)
         DO 31 K = 1 , 22
           IAMAIL(K) = NZMAIL(3*K)
   31    CONTINUE
         IAM2 = IAMAIL(3)
         IAM3 = IAMAIL(4)
         IAM5 = IAMAIL(6)
         IAM6 = IAMAIL(7)
         IAM7 = IAMAIL(8)
         IAM8 = IAMAIL(9)
         IAMB = IAMAIL(12)
         IAMC = IAMAIL(13)
         IAMD = IAMAIL(14)
         IAME = IAMAIL(15)
         IAMG = IAMAIL(17)
         IAMJ = IAMAIL(20)
         IAMK = IAMAIL(21)
         IAML = IAMAIL(22)
         DO 5 K=1,6
            NOMCRE(K) = M( IAMAIL(1) + 21 + K )
    5    CONTINUE
         NBELEM = M(IAM3)
C        ---  RESTITUER LA SD COOR :
         NIVC=NICOOR(NUMBER)
         CALL SDREST(M,'COOR',NFCOOR,NIVC,NZCOOR,16,NCCOOR,ICCOOR)
         IACOO2 = NZCOOR(9)
         IACOO4 = NZCOOR(15)
         NBLOC  = M(IACOO2 + 5)
         IF (NBLOC .NE. 1) THEN
            WRITE(IMPRIM,300) NBLOC
            CALL ARRET (10)
         ENDIF
         READ(NFCOOR) LE , (M(IACOO4 + K -1) , K = 1 , LE)
C        ---  RESTITUER LA SD B SI BESOIN :
         IEB = ABS(IOPTRA(2))
         IF ( IEB .GE. 10 )  IEB=ABS(IOPTRA(2))/10
         NFBKK = 0
         IF ( IEB .NE. 0 ) THEN
            NIVB = NIB(NUMBER)
            NFBKK  = NFB(NUMBER)
            CALL SDREST(M,'B   ',NFBKK,NIVB,NZB,16,NCB,ICB)
            IAB2 = NZB(9)
            IAB4 = NZB(15)
            NNO  = M(IAB2+6)
            IF ( NFBKK .LT. 0 ) THEN
               WRITE (IMPRIM,100)
               CALL ARRET(2)
            END IF
            ND = M(IAB2+8)
            NINDL1 = 1
            NNSEG = M(IAM3+1)
            CALL CONDL1(M,NNSEG,0,NIVM,0,NINDL1,LNOET,
     +                     NNOMAX,ND,NDLMAX)
            NOE1 = M(IAB2+6) + 1
            NTDLL = LRNDL1(NOE1,M,ND,NOE1,0)
            NITYNO = 1
            CALL COTYNO(M,0,NIVM,0,NITYNO,0)
            CALL SDREST(M,'TYNO',0,NITYNO,NZTYNO,25,NCT,ICT)
            IATY2 = M(ICT+8)
            IATY3 = M(ICT+11)
            IATY4 = M(ICT+14)
            IATY5 = M(ICT+17)
            IATY6 = M(ICT+20)
            IATY7 = M(ICT+23)
         ELSE
            IAB2 = 1
            IAB4 = 1
         END IF
C ------CONSTRUCTION D'UNE SD GEOM A PARTIR DES SD MAIL ET COOR.
      CONANC = .FALSE.
      IF ( ICMG ) THEN
         ICMG = .FALSE.
         CALL COMAGE (M,NFMAIL,NIVM,NFCOOR,NIVC,0,NIVM,1)
         CONANC = .TRUE.
      ENDIF
      CALL SDREST (M,'GEOM',0,NIVM,NZGEOM,25,NCGEOM,ICGEOM)
      IAN2 = M(ICGEOM + 8 )
      IAN3 = M(ICGEOM + 11 )
      IAN4 = M(ICGEOM + 14 )
      IAN5 = M(ICGEOM + 17 )
      IAN6 = M(ICGEOM + 20 )
      IAN7 = M(ICGEOM + 23 )
C     ---   MIN ET MAX DE L'OBJET :
      IF ( .NOT. IB ) GOTO 512
      IB = .FALSE.
      CALL TRMCMM(M,M,NUMBER,M(IAM2),M(IAM3),M(IAM5),M(IAM6),M(IAM7),
     +            M(IAM8),M(IAMB),M(IAMC),M(IAMD),M(IAME),M(IAMG),
     +            M(IAMJ),M(IAMK),M(IAN6),M(IAML),IEB,NFBKK,M(IAB2),
     +            M(IAB4),M(IAB4),IACNB,IACONO,
     +            M(IATY2),M(IATY4),M(IATY5),M(IATY7) )
C
      CALL TUERSD(M,'COOR',NIVC,1)
C     ---   LES FENETRES :
  512 CONTINUE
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
            SOFTCO = .FALSE.
            CALL TRMC3T (M,M(IAN2),M(IAN3),M(IAN4),IAN4,M(IAN5),IAN5,
     +             M(IAN6),M(IAN7),IOPTRA,NFB,NIB,M(IACNB),VALEUR,
     +             INDIC,M(IAMAIL(3)),M(IAMAIL(13)),M(IAMAIL(14)),
     +             M(IAMAIL(15)),M(IAMAIL(22)),NNO,A,
     +             NBELEM,SPECTR,VALIMP,COLIMP,ISELFA)
      IF ( SPECTR .EQ. -1000 ) THEN
         SPECTR = 1
         RETURN
      ENDIF
      NDES = NDES + 1
C     ---   MENU :
      IEN  = 0
      ILEG = 3
      CALL LEGMC3(M(IAN2),ILEG,IEN,LAR,IOPTRA,M,VALEUR,NBELEM)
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
C         ( CALL LIBENT(NEW) )
          IF ( NEWCHA .EQ. '?' ) THEN 
             CALL TRMENU('TRC3XX 3D ',IOPTRA(2))
             GOTO 19
          ELSE IF ( NEWCHA .EQ. '0' ) THEN
C            --- FINIR   --------------------------------------------
C             NEW = 0
             GO TO 11
          ELSE IF ( NEWCHA .EQ. '1' ) THEN
C            --- NOUVEAU TRACE   ------------------------------------
C             NEW    = 1
             IPAS   = 2
             IEZOOM = 0
             RETURN
          ELSE IF ( NEWCHA .EQ. '2' ) THEN
C            --- VUE SUIVANTE (PUSH)   ------------------------------
C             NEW = 2
             I = PILE(NUMBER)
             PILE(NUMBER) = PILE(NUMBER) + 1
             IF ( PILE(NUMBER) .GE. 6 ) THEN
                PILE(NUMBER) = 1
             END IF
             EXIST = .TRUE.
             EXISTD = .TRUE.
             IF ( ROTVS(I) ) EXIST = .FALSE.
             IF ( ROTVS(I) ) EXISTD = .FALSE.
             CALL CLEAN
             GOTO 6
          ELSE IF ( NEWCHA .EQ. '3' ) THEN
C            --- VUE PRECEDANTE (PULL)   ----------------------------
C             NEW = 3
             I = PILE(NUMBER)
             PILE(NUMBER) = PILE(NUMBER) - 1
             IF ( PILE(NUMBER) .LE. 0 ) THEN
                PILE(NUMBER) = 5
             END IF
             EXIST = .TRUE.
             EXISTD = .TRUE.
             IF ( ROTVP(I) ) EXIST = .FALSE.
             IF ( ROTVP(I) ) EXISTD = .FALSE.
             CALL CLEAN
             GOTO 6
          ELSE IF (NEWCHA.EQ.'E' .OR. NEWCHA.EQ.'P' .OR. NEWCHA.EQ.'T')
     +                                                             THEN
C            --- COUPES SUR ISOVALEURS OU VITESSES -------------------
             LCUT = .FALSE.
             IVERT = IVERTI(NUMBER,IMA)
             ALFA = ALPHA(NUMBER,IMA)
             BET  = BETA(NUMBER,IMA)
             IF ( ABS(IOPTRA(2))/10 .EQ. 1 ) THEN
                ICOOR = IACNB
             ELSE
                ICOOR = IAN6
             ENDIF
             CALL PLNCUT(M,A,OBSS,PVUU,IVERT,ALFA,BET,M(IAN2),M(IAN4),
     +                   M(IAN5),M(ICOOR),M(INAFF),IOPTRA,
     +                   M(IALIPO),EXIST,NEWCHA,IRET)
             IF ( IRET .EQ. 1 ) GOTO 19
             CALL CLEAN
             GOTO 69
          ELSE IF ( NEWCHA .EQ. 'Q' ) THEN
C            --- QUITTER LA COUPE
             IF ( A(0) .EQ. 1 ) THEN
                WRITE (IMPRIM,430)
                A(0) = 0
             ELSE
                CALL BIP(1)
                WRITE(IMPRIM,432)
             ENDIF
             GOTO 19
          ELSE IF ( NEWCHA .EQ. '4' .OR. NEWCHA.EQ.REDRAW  ) THEN
C            --- RAFRAICHIR   ---------------------------------------
C             NEW = 4
             NDES = NDES - 1
             CALL CLEAN
             GOTO 69
          ELSE IF ( NEWCHA .EQ. '5' ) THEN
C            --- ZOOM +   -------------------------------------------
C             NEW = 5
             IEZOOM = 1
             PVUNEW(1) = PVUU(1)
             PVUNEW(2) = PVUU(2)
             PVUNEW(3) = PVUU(3)
             ALFZOO = ALFA
             BETZOO = BET
             ROTVS( PILE(NUMBER) ) = .FALSE.
             ROTVP( PILE(NUMBER) ) = .FALSE.
             CALL CLEAN
             GOTO 18
          ELSE IF ( NEWCHA.EQ.'7' .OR. NEWCHA.EQ.'S' .OR. NEWCHA.EQ.'F'
     +              .OR.  NEWCHA.EQ.'X' .OR. NEWCHA.EQ.'C' ) THEN
C               ---- VALEUR ,EQUIPOTENTIEL OU VITESSE ---------------
                IF ( NEWCHA .EQ. 'C' ) THEN
                   NPROB = 0
                ELSE IF ( ABS(IOPTRA(2))/10 .EQ. 2 ) THEN
                   NPROB = 1
                ELSE IF ( ABS( IOPTRA(2) ) .EQ. 3 ) THEN
                   NPROB = 2
                   CALL PUSH
                   CALL NRMLST(OBSS(1),OBSS(2),OBSS(3),
     +                         PVUU(1),PVUU(2),PVUU(3),IVERT)
                   CALL PREPAR
                ELSE
                   CALL BIP(1)
                   WRITE(IMPRIM,415)
                   GOTO 19
                ENDIF
                IF ( ABS(IOPTRA(2))/10 .EQ. 1 ) THEN
                   ICOOR = IACNB
                ELSE
                   ICOOR = IAN6
                ENDIF
                CALL TRC3VA(M,X,Y,NEWCHA,IOPTRA,M(IAN2),M(IAN4),
     +          M(IAN5),M(ICOOR),M(INAFF),
     +          M(IACNB),M(IACNB),NPROB,OBSS,PVUU,
     +          IVERT,M(IALIPO),EXIST,VALEUR )
                IF ( NPROB .EQ. 2 ) CALL PULL
                GOTO 19
          ELSE IF ( NEWCHA .EQ. 'Z' ) THEN
C            --- ANNULATION DES POINTAGES MANUELS------------------
             FLENBR = 0
             WRITE (IMPRIM,420)
             GOTO 19
          ELSE IF ( NEWCHA .EQ. 'A' ) THEN
C            --- ANNULATION DU DERNIER POINTAGE MANUEL--------------
             FLENBR = MAX( 0 , FLENBR-1 )
             WRITE (IMPRIM,410)
             GOTO 19
          ELSE IF ( NEWCHA .EQ. '8' ) THEN
C            --- SOFT COPY   ---------------------------------------
C             NEW = 8
             SOFTCO = .TRUE.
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
C            INITIALISATION DE LA TABLE DE COULEUR DE L'IMPRIMENTE
C            CAS DU SOFT COPY =10
             IEZOOM = 10
             PILE(NUMBER) = PILE(NUMBER) - 1
             IF ( PILE(NUMBER) .LE. 0 ) PILE(NUMBER) = 1
             CALL TRNOFE(IELEG)
             CALL TRNOM3(IOPTRA,20.,20.)
C            AFFICHAGE
            CALL TRMC3T (M,M(IAN2),M(IAN3),M(IAN4),IAN4,M(IAN5),IAN5,
     +             M(IAN6),M(IAN7),IOPTRA,NFB,NIB,M(IACNB),VALEUR,
     +             INDIC,M(IAMAIL(3)),M(IAMAIL(13)),M(IAMAIL(14)),
     +             M(IAMAIL(15)),M(IAMAIL(22)),NNO,A,
     +             NBELEM,SPECTR,VALIMP,COLIMP,ISELFA)
             IF ( SPECTR .EQ. -1000 ) THEN
                SPECTR = 1
                WRITE(IMPRIM,899)
                GOTO 898
             ENDIF
             ILEG = 4
             IEN  = 0
             CALL TRNOL3(M(IAN2),ILEG,IEN,LAR,IOPTRA,RAPORT)
             ILEG = 3
             CALL TRNOL3(M(IAN2),ILEG,IEN,LAR,IOPTRA,RAPORT)
             IEZOOM = 0
             CALL DSPLAY(0)
  898        CONTINUE
             CALL FINSFT(ITERM,IPAR,IPAR(7),STRING)
C            RESTAURATION DU CONTEXTE DE DEPART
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
   20        CONTINUE
C            NEW = 7
             IER = 1
             I = PILE(NUMBER)
             J = PILE(NUMBER) +1
             IF ( J .GT. 5 ) J=1
             IF ( ILANG.EQ.1 ) THEN
                IF ( NEWCHA .EQ. '?' ) THEN
                   WRITE (IMPRIM,500) 
                ELSE IF ( NEWCHA .EQ. 'R' ) THEN
                   EXIST = .FALSE.
                   EXISTD = .FALSE.
                   ROTVS(I) = .TRUE.
                   ROTVP(J) = .TRUE.
                   IEZOOM = 3
                   IER = 0
                ELSE IF ( NEWCHA .EQ. 'L' ) THEN
                   EXIST = .FALSE.
                   EXISTD = .FALSE.
                   ROTVS(I) = .TRUE.
                   ROTVP(J) = .TRUE.
                   IEZOOM = 4
                   IER = 0
                ELSE IF ( NEWCHA .EQ. 'U' ) THEN
                   EXIST = .FALSE.
                   EXISTD = .FALSE.
                   ROTVS(I) = .TRUE.
                   ROTVP(J) = .TRUE.
                   IEZOOM = 5
                   IER = 0
                ELSE IF ( NEWCHA .EQ. 'D' ) THEN
                   EXIST = .FALSE.
                   EXISTD = .FALSE.
                   ROTVS(I) = .TRUE.
                   ROTVP(J) = .TRUE.
                   IEZOOM = 6
                   IER = 0
                ELSE IF ( NEWCHA .EQ. '+' ) THEN
                   ROTVS(I) = .FALSE.
                   ROTVP(J) = .FALSE.
                   IEZOOM = 7
                   IER = 0
                ELSE IF ( NEWCHA .EQ. '-' ) THEN
                   ROTVS(I) = .FALSE.
                   ROTVP(J) = .FALSE.
                   IEZOOM = 8
                   IER = 0
                END IF
             ELSE
                IF ( NEWCHA .EQ. '?' ) THEN
                   WRITE (IMPRIM,500)
                ELSE IF ( NEWCHA .EQ. 'D' ) THEN
                   EXIST = .FALSE.
                   EXISTD = .FALSE.
                   ROTVS(I) = .TRUE.
                   ROTVP(J) = .TRUE.
                   IEZOOM = 3
                   IER = 0
                ELSE IF ( NEWCHA .EQ. 'G' ) THEN
                   EXIST = .FALSE.
                   EXISTD = .FALSE.
                   ROTVS(I) = .TRUE.
                   ROTVP(J) = .TRUE.
                   IEZOOM = 4
                   IER = 0
                ELSE IF ( NEWCHA .EQ. 'H' ) THEN
                   EXIST = .FALSE.
                   EXISTD = .FALSE.
                   ROTVS(I) = .TRUE.
                   ROTVP(J) = .TRUE.
                   IEZOOM = 5
                   IER = 0
                ELSE IF ( NEWCHA .EQ. 'B' ) THEN
                   EXIST = .FALSE.
                   EXISTD = .FALSE.
                   ROTVS(I) = .TRUE.
                   ROTVP(J) = .TRUE.
                   IEZOOM = 6
                   IER = 0
                ELSE IF ( NEWCHA .EQ. '+' ) THEN
                   ROTVS(I) = .FALSE.
                   ROTVP(J) = .FALSE.
                   IEZOOM = 7
                   IER = 0
                ELSE IF ( NEWCHA .EQ. '-' ) THEN
                   ROTVS(I) = .FALSE.
                   ROTVP(J) = .FALSE.
                   IEZOOM = 8
                   IER = 0
                END IF
             ENDIF
             IF ( IER .EQ. 0 ) THEN
                CALL CLEAN
                GO TO 18
             ELSE
                CALL BIP(1)
                WRITE (IMPRIM,510) NEWCHA,ICHAR(NEWCHA)
                GOTO 19
             END IF
          END IF
      ELSE
C        PAS D'ENTREES SUR LE DEVICE
    9    WRITE (IMPRIM,520) 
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
C                 
 100  FORMAT(' %% ERREUR TRMC3G : B EN ACCES DIRECT NON PROGRAMME ')    #F
 300  FORMAT(' %% ERREUR TRMC3G STOP NBLOC = ',I4)                      #F
 410  FORMAT(' >> DERNIERE VALEUR ANNULEE .')                           #F
 415  FORMAT(' >> CHOIX IMPOSSIBLE POUR CETTE OPTION ')                 #F
 420  FORMAT(' >> ANNULATION DES VALEURS MANUELLES . ')                 #F
 430  FORMAT(' >> COUPE ANNULEE')                                       #F
 432  FORMAT(' >> PAS DE COUPE EN COURS')                               #F
 500  FORMAT(' DROITE GAUCHE HAUT BAS PRES LOIN ')                      #F
 510  FORMAT(' MAUVAIS CHOIX RECOMMENCEZ! ',A1,I4)                      #F
 520  FORMAT('  --  CONTINUER (OUI-NON) ?  ')                           #F
 899  FORMAT(' ** ERREUR TRMC3G : LA SOFTCOPIE N''A PAS ETE FAITE')     #F
C
C100  FORMAT(' %% ERROR TRMC3G : B IN DIRECT ACCESS  NOT POSSIBLE ')    #GB
C300  FORMAT(' %% ERROR TRMC3G STOP NBLOC = ',I4)                       #GB
C410  FORMAT(' >> LAST VALUE CANCELED.')                                #GB
C415  FORMAT(' >> IMPOSSIBLE CHOICE FOR THIS OPTION ')                  #GB
C420  FORMAT(' >> MANUAL VALUES CANCELED.')                             #GB
C430  FORMAT(' >> CUT CANCELED')                                        #GB
C432  FORMAT(' >> NO CUT SUPPLIED')                                     #GB
C500  FORMAT(' RIGHT LEFT UP DOWN CLOSE FAR ')                          #GB
C510  FORMAT(' NOT AVAILABLE CHOICE     ! ',A1,I4 )                     #GB
C520  FORMAT(' --  CONTINUE (YES-NO) ?  ')                              #GB
C899  FORMAT(' ** ERROR TRMC3G  : CAN''T DO THE SOFTCOPIE')             #GB
C
      END

