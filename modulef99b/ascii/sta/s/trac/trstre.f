      SUBROUTINE TRSTRE(M,XM,DM,IPAS,NFMAIL,NIMAIL,NFCOOR,NICOOR,
     +                  NFTAE,NITAE,IOPTRA,INDIC)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DESSIN DES S.D MAIL ET COOR AVEC LE CHAMP DES CONTRAINTES
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  IPAS : COMPTEUR DE PASSAGE ( 1 AU PREMIER APPEL )
C  M,NF(NI)MAIL(COOR) : SUPER TABLEAU ET S.D. MAIL ET COOR
C  IOPTRA : LES CHOIX POUR LE TRACE
C      IOPTRA(1)  : TRACE DU MAILLAGE
C                  0 : PAS DE TRACE
C                  1 : TRIANGULATION
C                  2 : CONTOUR SEUL
C                  3 : FRONTIERE REFERENCEE
C                  4 : TRIANGULATION SHRINKEE
C      IOPTRA(2)  : TYPE DE TRACE DES CONTRAINTES
C                  1 : CONTRAINTES PRINCIPALES
C                  2 : UN CRITERE DE TRESCA
C                  3 : UN CRITERE DE VON-MISES
C                  4 : ZONE PLASTIQUE VON-MISES
C                  5 : ZONE PLASTIQUE DRUCKER-PRAGER
C      IOPTRA(3)  : TRACE DES NUMEROS
C                    0 : PAS DE NUMEROS
C                    1 : ELEMENTS             , 2 : POINTS
C                    3 : NOEUDS               , 4 : NOEUDS REFERENCES
C                    5 : SOUS-DOMAINE         , 6 : TOUTES REFERENCES
C                    7 : REFERENCES POINTS    , 8 : REFERENCES ARETES
C      IOPTRA(4)  : SELECTION DES NUMEROS DE REFERENCES OU S-D
C                    0 : TOUS LES NUMEROS
C                    N : LE NUMERO N SEULEMENT
C      IOPTRA(5)  : TYPE DE TRAIT POUR LE MAILLAGE
C      IOPTRA(6)  : OPTION POUR LES FLECHES
C      IOPTRA(7)  : OPTION  1 : C.P. , 2 : D.P.
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE  B. MULLER E. SALTEL  INRIA 1987
C  ...................................................................
      DIMENSION M(*),IOPTRA(8),XM(*),NIMAIL(10),NITAE(10)
      INTEGER PILE,NELE(9),INDIC(*),SPECTR
      CHARACTER*8 DATE,DATES,KINFO*80,OUINON*4,TEXTE*30
      CHARACTER NEWCHA*1
      DIMENSION NZMAIL(67),NZCOOR(16),NZTAE(22),
     +     IAMAIL(22),IATAE(7)
      DIMENSION  NONO(20),NOPOI(8),COORP(24),NREF(26)
      DOUBLE PRECISION DM(*),CONTR(4)
      DOUBLE PRECISION D1,D2,D3,D4,D5,DIRMAX,TREMAX,VMIMAX,DIRX1,DIRY1
      LOGICAL ITEST,ISORT
      COMMON/TRAVA1/NTITRE(20),NDATE(2),NOMCRE(6),IFIL(5)
C     ******  COMMON POUR LE TRACE :
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDES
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
      COMMON/ COMSNU /SEUILP(5),COHES(5),FRICTI(5),XNU(3,10),NEPLAS

      INTEGER MAXISO
      PARAMETER (MAXISO=200)
      REAL VALEUR(MAXISO),VALIMP(MAXISO)
      INTEGER INDICC(MAXISO),COLIMP(MAXISO)
      INTEGER COL(MAXISO)

      include 'key_board.ins'


C
C     FORMAT(' CONTINUER ?') VOIR A LA FIN ( TERMINAL IMPRIMANTE )
      LOGICAL FFAC,FCUR
      TEXTE  = ' '
      IMPRIM = IINFO('IMPRIMANTE')
      ILANG  = IINFO('LANGUE')
      IDIR   = 0
      IF (IPAS .LT . 0) THEN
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
C        ---  RESTITUER LA SD MAIL :
      NIVEAU = NIMAIL(NUMBER)
      CALL SDREST(M,'MAIL',NFMAIL,NIVEAU,NZMAIL,67,NCMAIL,ICMAIL)
      DO 31 K = 1 , 22
         IAMAIL(K) = NZMAIL(3*K)
   31 CONTINUE
      IAN2 = IAMAIL(3)
      IAN3 = IAMAIL(4)
      IANC = IAMAIL(13)
      IANL = IAMAIL(22)
      DO 5 K=1,6
         NOMCRE(K) = M( IAMAIL(1) + 21 + K )
    5 CONTINUE
      NTYELM =M(IAMAIL(3) + 2)
      CALL TUER('IANO',M)
      CALL READRE(1,'IANO',IANO,NTYELM,M,NRET)
      DO 10 K = 0, NTYELM-1
        IADJ = M(IAMAIL(17)+K)
        M(IANO+K) =  M(IAMAIL(20) + IADJ) + 1
   10 CONTINUE
C     ---  RESTITUER LA SD COOR :
      CALL SDREST(M,'COOR',NFCOOR,NIVEAU,NZCOOR,16,NCCOOR,ICCOOR)
      IACOO2 = NZCOOR(9)
      IACOO4 = NZCOOR(15)
      NBLOC  = M(IACOO2 + 5)
      IF (NBLOC .NE. 1) THEN
         PRINT *, ' ERREUR TRSTRE STOP NBLOC = ',NBLOC
         CALL ARRET (10)
      END IF
      READ(NFCOOR) LE , (M(IACOO4 + K -1) , K = 1 , LE)
C     ---  RESTITUER LA SD TAE :
      NIVEAU = NITAE(NUMBER)
      CALL SDREST(M,'TAE ',NFTAE,NIVEAU,NZTAE,22,NCTAE,ICTAE)
      DO 32 K = 1 , 7
        IATAE(K) = NZTAE(3*K)
   32 CONTINUE
C        LIRE SUR NFTAE :
      IAT2 = IATAE(3)
      IAT5 = IATAE(6)
      IAT6 = IATAE(7)
C     ---   CAS PARTICULIER DE COQUES ? ( AMONT OU AVAL )
      ICOQUE = 0
      IF ( M(IAN3+13) .EQ. ICHAR4('ARGC') .OR.
     +       M(IAN3+13) .EQ. ICHAR4('ARGA') ) THEN
         WRITE(IMPRIM,*) '   -- AMONT ( 1 ) OU AVAL ( 2 ) ? '
         CALL LIBENT(ICOQUE)
      END IF
      NE = M( IAT2 )
      NOPFI = M ( IAN2 + 11 )
C
      CALL MAXTAM(M,IASTR,LSTR)
      LSTR = LSTR - 12
      CALL READRE(2,':STR',IASTR,LSTR,M,NRET)
C
      LSTR = LSTR / 13
      IAC1 = IASTR
      IAC2 = IAC1  + 2 * LSTR
      IAC3 = IAC2  + 4 * LSTR
      IAC4 = IAC3  + 2 * LSTR
C
      DIRMAX = 0.D0
      TREMAX = 0.D0
      VMIMAX = 0.D0
      NBCROI = 0
      NBNUM  = 0
C
      IA = 1
      DO 93 N = 1,NE
         READ (NFTAE) LE,(M(IAT5-1+I),I=1,LE)
         READ (NFTAE) LE,NMAS1,(M(IAT6-2+I),I=2,LE)
         IF ( NOPFI .EQ. 1 ) THEN
            READ (NFMAIL) LE,(M(IANL+J-1),J=1,LE)
         END IF
         CALL CLMAI5(M(IAN2),M(IANC),M(IANL),M(IACOO4),IA,NTYE,NDSDE,
     +                  NNO,NONO,NPO,NOPOI,COORP,NREF,NCGE,1)
         IF ( NCGE .EQ. 3 ) NOPOI(4) = 0
C        ---   SELECTION DES ELEMENTS A TRAITER   ---
         CALL SELECC(IELEM,N,INDIC,LINDIC,NDSDE,IELSEC)
         IF ( IELSEC .EQ. 0 ) GO TO 93
C        ---      TYPE DU TABLEAU DES CONTRAINTES     ---
         NTY2 = M(IAT6+6)
         IF ( NTY2 .NE. 5 ) THEN
            WRITE (IMPRIM,*) ' %% PB TRSTRE : TYPE TAE '
            STOP
         END IF
         NC   = M( IAT6 + 8 )
C        ---     NC = NOMBRE DE COMPOSANTES = 3 EN 2D (4 COQUE)  ---
         IF ( NC .NE. 3 .AND. NC .NE. 4 ) THEN
            WRITE (IMPRIM,*) ' %% ERREUR TRSTRE : NBRE DE COMPOSANTES '
            STOP
         END IF
         NDSM = M( IAT6 + 7 )
         NP   = M( IAT6 + 5 )
C
C        LES TABLEAUX EFFECTIFS SONT TAE62( NDSM, NP)
C                                    TAE63( NDSM, NC, NP)
C        DECALAGE DE TAE62 ET TAE63
         IASIT3 = M( IAT6 + 2 )
         IASIT2 = M( IAT6 + 1 )
         IADEB1 = IAT6 + IASIT2 - 1
         IADEB2 = ( IAT6 + IASIT3 - 1 ) / 2
         NC1 = NC * NDSM
C        ELEMENT PARTICULIER : TEST COQUE AMONT OU AVAL
         MINI = 1
         IF ( ICOQUE .GT. 0 ) THEN
            MINI = 1 + 6 * (ICOQUE-1)
            NP  = 6
         END IF
         DO 92 NBPOIN = MINI , MINI + NP - 1
C
C           ADRESSE DE TAE63(I,J,K) = (K-1)*NDSM*NC + (J-1)*NDSM + I
C
            NBPO1 = (NBPOIN-1)*NC1 + NDSMT + IADEB2
            IF ( NC .EQ. 3 ) THEN
C              ---    CONTR(1)=TAE63(NDSMT,1,NBPOIN)    ---
C              ---    CONTR(2)=TAE63(NDSMT,3,NBPOIN)    ---
C              ---    CONTR(3)=TAE63(NDSMT,2,NBPOIN)    ---
               CONTR(1) = DM(NBPO1)
               CONTR(2) = DM(NBPO1+2*NDSM)
               CONTR(3) = DM(NBPO1+NDSM)
               CONTR(4) = CONTR(2)
            ELSE  IF ( NC .EQ. 4 ) THEN
               IF ( ICOQUE .NE. 0 ) THEN
C                 ---    CONTR(1)=TAE63(NDSMT,1,NBPOIN)    ---
C                 ---    CONTR(2)=TAE63(NDSMT,3,NBPOIN)    ---
C                 ---    CONTR(3)=TAE63(NDSMT,2,NBPOIN)    ---
C                 ---    CONTR(4)=TAE63(NDSMT,4,NBPOIN)    ---
                  CONTR(1) = DM(NBPO1)
                  CONTR(2) = DM(NBPO1+2*NDSM)
                  CONTR(3) = DM(NBPO1+NDSM)
                  CONTR(4) = DM(NBPO1+3*NDSM)
               ELSE
C                 ---    CONTR(1)=TAE63(NDSMT,2,NBPOIN)    ---
C                 ---    CONTR(2)=TAE63(NDSMT,4,NBPOIN)    ---
C                 ---    CONTR(3)=TAE63(NDSMT,1,NBPOIN)    ---
                  CONTR(1) = DM(NBPO1+NDSM)
                  CONTR(2) = DM(NBPO1+3*NDSM)
                  CONTR(3) = DM(NBPO1)
                  CONTR(4) = CONTR(2)
               END IF
            END IF
            NBCROI = NBCROI + 1
            IF ( NBCROI .GT. LSTR ) THEN
               WRITE(IMPRIM,*) ' %% ERREUR TRSTRE : TAILLE DE M '
               STOP
            END IF
C           ---   PREMIERE PARTIE DU TABLEAU :STR   ---
C           ---   COORDONNEES DES POINTS DE CALCUL DES CONTRAINTES
            XM(IAC1    ) = XM(IADEB1 + 2*NBPOIN - 1 )
            XM(IAC1 + 1) = XM(IADEB1 + 2*NBPOIN     )
            IAC1 = IAC1 + 2
C           ---   DEUXIEME PARTIE DU TABLEAU :STR   ---
            IF ( IOPTRA(2) .LT. 4 ) THEN
C              ---   LES CONTRAINTES PRINCIPALES   ---
               CALL VPM2DD(CONTR,D1,D2,DIRX1,DIRY1,IRES)
               IF(IRES.NE.0)THEN
                 WRITE(IMPRIM,*)' %% ERREUR TRSTRE VALEUR PROPRES',CONTR
                 GOTO 92
               ENDIF
               XM(IAC2     ) = D1
               XM(IAC2 + 1 ) = D2
               IF ( ABS(D1) .GT. DIRMAX ) DIRMAX = ABS(D1)
               IF ( ABS(D2) .GT. DIRMAX ) DIRMAX = ABS(D2)
               IF ( IOPTRA(7) .EQ. 0 ) THEN
C                 C.P. ( TRESCA PUIS VON-MISES )
                  D4 = MAX( D1,D2,0.D0 ) - MIN( D1,D2,0.D0 )
                  D5 = D1*D1 + D2*D2 - D1*D2
               ELSE IF ( IOPTRA(7) .EQ. 1 ) THEN
C                 D.P. ISOTROPE ( TRESCA PUIS VON-MISES )
                  D3 = XNU(1,NDSDE) * ( CONTR(1) + CONTR(2) )
                  D4 = MAX( D1,D2,D3 ) - MIN( D1,D2,D3 )
                  D5 = D1*D1 + D2*D2 + D3*D3 - D1*D2 - D1*D3 - D2*D3
               ELSE IF ( IOPTRA(7) .EQ. -1 ) THEN
C                 D.P. ORTHOTROPE ( TRESCA PUIS VON-MISES )
                  D3 = XNU(2,NDSDE) * CONTR(1) + XNU(3,NDSDE)*CONTR(2)
                  D4 = MAX( D1,D2,D3 ) - MIN( D1,D2,D3 )
                  D5 = D1*D1 + D2*D2 + D3*D3 - D1*D2 - D1*D3 - D2*D3
               ELSE
C                 D.P. ANISOTROPE ( TRESCA )
C                 IMPOSSIBLE
               END IF
               IF ( D4 .GT. TREMAX ) TREMAX = D4
               IF ( D5 .GT. VMIMAX ) VMIMAX = D5
               XM(IAC2 + 2 ) = D4
               XM(IAC2 + 3 ) = D5
               IAC2 = IAC2 + 4
C              ---   TROISIEME PARTIE DU TABLEAU :STR   ---
C              ---   LES DIRECTIONS PRINCIPALES   ---
               XM(IAC3     ) = DIRX1
               XM(IAC3 + 1 ) = DIRY1
               IAC3 = IAC3 + 2
            ELSE
               XM(IAC2     ) = CONTR(1)
               XM(IAC2 + 1 ) = CONTR(3)
               XM(IAC2 + 2 ) = CONTR(2)
               IAC2 = IAC2 + 3
            END IF
C           ---   QUATRIEME PARTIE DU TABLEAU :STR   ---
C           ---   LES NUMEROS DES SOMMETS   ---
            IF ( NBPOIN .EQ. 1) THEN
               M(IAC4  ) = NP
               DO 91 J=1,4
                  M(IAC4 + J ) = NOPOI(J)
   91          CONTINUE
               NBNUM = NBNUM + 1
               IAC4 = IAC4 + 5
            END IF
   92    CONTINUE
   93 CONTINUE
      DIRMA1 = DIRMAX
      TREMA1 = TREMAX
      IF ( IOPTRA(2) .LT. 4 ) THEN
         VMIMAX = SQRT( VMIMAX )
         ILONG = 8
       ELSE
         ILONG = 5
      END IF
      VMIMA1 = VMIMAX
C        ---   COMPRESSION DE ':STR'    ---
      LONG2 = 2 * NBCROI
      LONG4 = 4 * NBCROI
      LONG3 = 3 * NBCROI
      LONG5 = 5 * NBNUM
      IAC1 = IASTR
      IAC2 = IAC1 + 2 * LSTR
      IAC3 = IAC2 + 4 * LSTR
      IAC4 = IAC3 + 2 * LSTR
      IF ( IOPTRA(2) .LT. 4 ) THEN
C        ---  PARTIES 1 2 3 ET 4 :
         CALL TRTATA( M(IAC2) , M(IAC1+LONG2)             , LONG4 )
         CALL TRTATA( M(IAC3) , M(IAC1+LONG2+LONG4)       , LONG2 )
         CALL TRTATA( M(IAC4) , M(IAC1+LONG2+LONG4+LONG2) , LONG5 )
      ELSE
C        ---   PARTIES 1 2 ET 4 :
         CALL TRTATA( M(IAC2) , M(IAC1+LONG2)       , LONG3 )
         CALL TRTATA( M(IAC4) , M(IAC1+LONG2+LONG3) , LONG5 )
      END IF
      LSTR = ILONG * NBCROI + 5 * NBNUM
      CALL READRE(2,':STR',IASTR,LSTR,M,NRET)
C     ---   MIN ET MAX DE L'OBJET :
      IAC4 = IACOO4
      CALL TRSTMM(M,M,NUMBER,M(IAN2),M(IAN3),M(IAC4))
C
C        INITIALISATION DES VRAIES MASQUES
C
         CALL REMPMA(LONGTA(NUMBER),IPAS)
C     ---   LES FENETRES :
      CALL TRNOFE(IELEG)
   18 CONTINUE
C     ---   LES MASQUES :
      CALL TRNOMA(IELEG,LONGTA(NUMBER))
C
C     ---   CONSTRUIRE LES ARETES ( SAUF SI ELLES EXISTENT ) :
C
      IF ( LONGTA(NUMBER) .EQ. - 1 ) THEN
         NCOPNP = M( IAMAIL(3) + 7 )
         NE     = M( IAMAIL(4) )
         NP     = M( IAMAIL(4) + 2 )
C        ---   LE NOM DU TABLEAU FLAGANT LES POINTS DU CONTOUR :
         WRITE (OUINON,'(A3,I1)') 'XP0',NUMBER-1
         CALL READRE(1,OUINON,IAD,     NP,M,NRET)
         IAPO(NUMBER) = IAD
         CALL MAXTAM(M,IAD,LONG)
         LONGUE = ( LONG - 10 ) / 6
         LONGTA(NUMBER) = LONGUE
C        ---   LE NOM DU TABLEAU DES ARETES DE L'OBJET :
         WRITE (OUINON,'(A3,I1)') 'AO0',NUMBER-1
         CALL READRE(1,OUINON,IAD,4*LONGUE,M,NRET)
         CALL READRE(1,'XTRI',ITRI, 2*LONGUE,M,NRET)
         CALL CONSAR(NE,NP,NCOPNP,NELE,M(IAMAIL(22)),M(IAMAIL(13)),
     +               M(ITRI),M(IAD),LONGUE,LAR,M(IAPO(NUMBER)),'MAIL')
         LARET(NUMBER) = LAR
         CALL TUER('XTRI',M)
         CALL READRE(1,OUINON,IAD,4*LAR,M,NRET)
         IARET(NUMBER) = IAD
C        ---   LE NOM DU TABLEAU DU NOMBRE DES ELEMENTS DE L'OBJET :
         WRITE (OUINON,'(A3,I1)') 'NE0',NUMBER-1
         CALL READRE(1,OUINON,IADE,7,M,NRET)
         IARDEP(NUMBER) = IADE
         CALL TRTATA(NELE,M(IADE),7)
      END IF
      IOPTR3 = IOPTRA(3)
   69 CONTINUE
         IOPTR1 = IOPTRA(1)
         IAR = IARET(NUMBER)
         IADE = IARDEP(NUMBER)
         LAR = LARET(NUMBER)
    6    CONTINUE
         IANK = IAMAIL(21)
         SPECTR =1
         CALL TRSTGE(M,M(IAN2),M(IAN3),M(IADE),M(IANC),M(IANK),M(IAC4),
     +        M(IANL),IOPTRA,M(IAR),LAR,NUMBER,
     +        DIRMA1,TREMA1,VMIMA1,M(IASTR),M(IASTR),NBCROI,NBNUM,
     +            M(IANO),INDICC,COL,VALEUR,SPECTR,VALIMP,COLIMP)
         NDES = NDES + 1
         IOPTRA(1) = IOPTR1
         IOPTRA(3) = IOPTR3
C     ---   MENU :
      IEN  = 0
      ILEG = 3
      IF ( IEZOOM.NE.2 .AND. IEZOOM.NE.4 )
     +  CALL TRSTLE(IOPTRA,M(IAN2),M(IAN3),COL,VALEUR,M(IADE),ILEG,IEN,
     +              LAR)
      ISAVZ=IEZOOM
      IEZOOM = 0
      CALL DSPLAY(0)
      IF ( IDIR .EQ. 2 ) GO TO 11
   19 CONTINUE
      IF(FCUR)THEN
C         ENTREES POSSIBLES SUR LE DEVICE
C         !!!  SI GETXYC NE MARCHE PAS ( PAS DE SOURIS ) :
C              UTILISER NEW A LA PLACE DE NEWCHA       !!!
C              CALL LIBENT(NEW)
          IMA = PILE(NUMBER)
          CALL GETXYC(X1,Y1,NEWCHA)
          IF ( NEWCHA .EQ. '?' ) THEN 
             CALL TRMENU('TRSTXX 2D ',IOPTRA(2))
             GO TO 19
          ELSE IF ( NEWCHA .EQ. '0' ) THEN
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
             NDES = NDES - 1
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
C             NEW = 5
             GOTO 18
          ELSE IF ( NEWCHA .EQ. '6' ) THEN
C            ---   ZOOM -   -----------------------------------------
             CALL ZOOMMO(X1,Y1,IMA)
             GOTO 18
          ELSE IF ( NEWCHA .EQ. '7' ) THEN
C            ---   RAFRAICHIR   -----------------------------------
             NDES = NDES - 1
             CALL CLEAN
             GOTO 69
          ELSE IF ( NEWCHA .EQ. '8' ) THEN
C            --- SOFT COPY   ---------------------------------------
C            SAUVETAGE DU CONTEXTE
C            NOUVEAU CONTEXTE
             IEZOOM=ISAVZ
             CALL SOFOPE(ITERM,IPAR,IELEG)
             CALL TRNOMA(IELEG,LONGTA(NUMBER))
             IAR = IARET(NUMBER)
             IADE = IARDEP(NUMBER)
             LAR = LARET(NUMBER)
C            AFFICHAGE
             CALL TRSTGE(M,M(IAN2),M(IAN3),M(IADE),M(IANC),M(IANK),
     +            M(IAC4),M(IANL),IOPTRA,M(IAR),LAR,NUMBER,
     +            DIRMA1,TREMA1,VMIMA1,M(IASTR),M(IASTR),NBCROI,NBNUM,
     +            M(IANO),INDICC,COL,VALEUR,SPECTR,VALIMP,COLIMP)
            IEN  = 0
            ILEG = 3
            IF ( IEZOOM.NE.2 .AND. IEZOOM.NE.4 )
     +          CALL TRSTLE(IOPTRA,M(IAN2),M(IAN3),COL,VALEUR,M(IADE)
     +                     ,ILEG,IEN,LAR)
             CALL SOFFIN(ITERM,IPAR,IELEG)
             CALL TRNOMA(IELEG,LONGTA(NUMBER))
            GO TO 69
          ELSE IF (NEWCHA .EQ. '9') THEN
C          HARDCOPY DE L'ECRAN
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
      DO 20 I=1,NBRESD
         WRITE (OUINON,'(A3,I1)') 'AO0',I-1
         CALL TUER(OUINON,M)
         WRITE (OUINON,'(A3,I1)') 'XP0',I-1
         CALL TUER(OUINON,M)
         WRITE (OUINON,'(A3,I1)') 'NE0',I-1
         CALL TUER(OUINON,M)
   20 CONTINUE
         CALL TUER('IANO',M)
      IF(IOPTRA(2) .EQ. 3) THEN
C    DESTRUCTION DES TABLEAUX NECESSAIRES AUX VITESSES
         CALL TUER('COVI',M)
         CALL TUER('NOVI',M)
      ENDIF
      IPAS = 4
      END
