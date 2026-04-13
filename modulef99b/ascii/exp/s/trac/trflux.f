      SUBROUTINE TRFLUX(M,XM,DM,IPAS,NFMAIL,NIMAIL,NFCOOR,NICOOR,
     +                  NFTAE,NITAE,IOPTRA,INDIC,ITYPE,NUMREF,
     +                  VALEUR,SPECTR,VALIMP,COLIMP)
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
C      IOPTRA(2)  : TYPE DU TRACE CONTRAINTES
C                   0 : MAILLAGE
C                  -2 : TEMPERATURE
C                  -3 : FLUX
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
C      IOPTRA(6)  : OPTION POUR LES FLECHES  POUR LES FLUX
C                   TYPE DU TRAIT POUR LES TEMPERATURES
C      NUMREF     : NUMREF(1) = 0 ON VISUALISE LES FLUX PARTOUT
C                   NUMREF(1) <>0 ON VISUALISE LES FLUX SUR LES
C                   NUMREF(1) NUMERO DE REFERENCES STOCKEES DANS
C                   NUMREF(2:NUMREF(1)+1)
C                   NUMREF(1)  < 0 ON VISUALISE TOUTES LES REFERENCES
C  SPECTR : CHOIX DU SPECTRE DE COULEURS POUR LES ISOVALEURS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : B. MULLER  INRIA 1987
C  ...................................................................
      DIMENSION M(*),IOPTRA(8),XM(*),NIMAIL(10),NITAE(10)
     +              ,VALEUR(*)
      INTEGER PILE,IBUF(1),NELE(9),INDIC(*),NUMREF(*),SPECTR,
     +       COLIMP(0:10),VALIMP(10)
      CHARACTER*8 DATE,DATES,KINFO*80,OUINON*4,TEXTE*30
      CHARACTER NEWCHA*1
      DIMENSION NZMAIL(67),NZCOOR(16),NZTAE(22),
     +     IAMAIL(22),IATAE(7)
      DOUBLE PRECISION DM(*)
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
      INTEGER MAXISO
      PARAMETER(MAXISO=200)
      INTEGER COL(MAXISO)

      include 'key_board.ins'

C
C     FORMAT(' CONTINUER ?') VOIR A LA FIN ( TERMINAL IMPRIMANTE )
      LOGICAL FCUR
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
         PRINT *, ' ERREUR TRFLUX STOP NBLOC = ',NBLOC
         CALL ARRET (10)
      END IF
      READ(NFCOOR) LE , (M(IACOO4 + K -1) , K = 1 , LE)
C     ---  RESTITUER LA SD TAE :
      IF (IOPTRA(2) .NE. 0) THEN
        NIVEAU = NITAE(NUMBER)
        CALL SDREST(M,'TAE ',NFTAE,NIVEAU,NZTAE,22,NCTAE,ICTAE)
        DO 32 K = 1 , 7
         IATAE(K) = NZTAE(3*K)
   32   CONTINUE
        IF (IOPTRA(2) .EQ. -3) THEN
C     ---  FLUX
          CALL TRFLMM(M,XM,DM,M(IAN2),M(IAN3),M(IANC),M(IACOO4),M(IANL)
     +        ,NFTAE,IASTR,IPOIN,IATAE,INDIC,NFMAIL,NUMREF,DIRMA1)
          IASTR1 = IASTR
        ELSE IF (IOPTRA(2) .EQ. -2) THEN
C     ---   TEMPERATURE
          CALL TRTEMM(M,XM,DM,M(IAN2),M(IAN3),M(IANC),M(IACOO4),M(IANL),
     +         NFTAE,IASTR,IATAE,NFMAIL)
          IASTR1 = IASTR + M(IAN3 )
        ENDIF
        IF (IASTR .LT. 0) RETURN
       ENDIF
C     ---   MIN ET MAX DE L'OBJET :
       IAC4 = IACOO4
C     ---   LES FENETRES :
        CALL TRSTMM(M,M,NUMBER,M(IAN2),M(IAN3),M(IAC4))
C        INITIALISATION DES VRAIES MASQUES
C
         CALL REMPMA(LONGTA(NUMBER),IPAS)
C        ---   LES FENETRES :
         CALL TRNOFE(IELEG)
   18 CONTINUE
C     ---   LES MASQUES :
      IDEP1 = IDEP
      CALL TRNOMA(IELEG,LONGTA(NUMBER))
C
C     PRISE EN COMPTE DE LA LONGUEUR DE LA FLECHE
C      ON AJOUTE 2 CM AUX DIMENSION DE L'OBJET
      IF (IOPTRA(2) .EQ. -3 .AND. IDEP1 .EQ. 1) THEN
        NUMOBJ = 0
        FLEC = MIN(2.,FLECHE)
        CALL UCMUOB(FLEC,FLEC,OBX,OBY,0,NUMOBJ,0)
        KK = PILE(NUMBER)
        XMIM(NUMBER,KK) = XMIM(NUMBER,KK) - OBX
        XMAM(NUMBER,KK) = XMAM(NUMBER,KK) + OBX
        YMIM(NUMBER,KK) = YMIM(NUMBER,KK) - OBY
        YMAM(NUMBER,KK) = YMAM(NUMBER,KK) + OBY
       ENDIF
C
C     ---   CONSTRUIRE LES ARETES ( SAUF SI ELLES EXISTENT ) :
C
      IF ( LONGTA(NUMBER) .EQ. - 1 ) THEN
C        REMPLISSAGE AUTOMATIQUE DE LA PILE DE L'OBJET NUMBER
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
         CALL READRE(1,OUINON,IADE,9,M,NRET)
         IARDEP(NUMBER) = IADE
         CALL TRTATA(NELE,M(IADE),9)
      END IF
      IOPTR3 = IOPTRA(3)
   69 CONTINUE
         IOPTR1 = IOPTRA(1)
         IAR = IARET(NUMBER)
         IADE = IARDEP(NUMBER)
         LAR = LARET(NUMBER)
    6    CONTINUE
         NBNUM = 0
         IANK = IAMAIL(21)
         CALL TRSTGE(M,M(IAN2),M(IAN3),M(IADE),M(IANC),M(IANK),M(IAC4),
     +        M(IANL),IOPTRA,M(IAR),LAR,NUMBER,
     +        DIRMA1,TREMA1,VMIMA1,M(IASTR),M(IASTR1),IPOIN,NBNUM,
     +            M(IANO),INDIC,COL,VALEUR,SPECTR,VALIMP,COLIMP)
         NDES = NDES + 1
         IOPTRA(1) = IOPTR1
         IOPTRA(3) = IOPTR3
C     ---   MENU :
      IEN  = 0
      ILEG = 3
      IF ( IEZOOM.NE.2 .AND. IEZOOM.NE.4 )
     +  CALL TRSTLE(IOPTRA,M(IAN2),M(IAN3),M,VALEUR,M(IADE),ILEG,I
     +     EN,LAR)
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
             CALL TRMENU('TRFLUX 2D ',IOPTRA(2))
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
          ELSE IF ( NEWCHA .EQ. '4' .OR.NEWCHA.EQ.REDRAW) THEN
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
C            ---   RAFRAICHIR   -----------------------------------
C             NEW = 4
             NDES = NDES - 1
             CALL CLEAN
             GOTO 69
          ELSE IF ( NEWCHA .EQ. '8' ) THEN
C            --- SOFT COPY   ---------------------------------------
C            SAUVETAGE DU CONTEXTE
             IBUF(1) = 0
             IEZOOM=ISAVZ
             CALL SOFOPE(ITERM,IPAR,IELEG)
             CALL TRNOMA(IELEG,0)
             IF (IOPTRA(2) .EQ. -3) THEN
               FLEC = MIN(2.,FLECHE)
               NUMOBJ = 0
               CALL UCMUOB(FLEC,FLEC,OBX,OBY,0,NUMOBJ,0)
               KK = PILE(NUMBER)
               XMIM(NUMBER,KK) = XMIM(NUMBER,KK) - OBX
               XMAM(NUMBER,KK) = XMAM(NUMBER,KK) + OBX
               YMIM(NUMBER,KK) = YMIM(NUMBER,KK) - OBY
               YMAM(NUMBER,KK) = YMAM(NUMBER,KK) + OBY
             ENDIF
             IAR = IARET(NUMBER)
             IADE = IARDEP(NUMBER)
             LAR = LARET(NUMBER)
C            AFFICHAGE
             CALL TRSTGE(M,M(IAN2),M(IAN3),M(IADE),M(IANC),M(IANK),
     +            M(IAC4),M(IANL),IOPTRA,M(IAR),LAR,NUMBER,
     +            DIRMA1,TREMA1,VMIMA1,M(IASTR),M(IASTR1),IPOIN,NBNUM,
     +            M(IANO),INDIC,COL,VALEUR,SPECTR,VALIMP,COLIMP)
            IEN  = 0
            ILEG = 3
            IF ( IEZOOM.NE.2 .AND. IEZOOM.NE.4 )
     +          CALL TRSTLE(IOPTRA,M(IAN2),M(IAN3),M,VALEUR,M(IADE),
     +            ILEG,IEN,LAR)
            CALL SOFFIN(ITERM,IPAR,IELEG)
            CALL TRNOMA(IELEG,0)
             IF (IOPTRA(2) .NE. 0) THEN
               FLEC = MIN(2.,FLECHE)
               NUMOBJ = 0
               CALL UCMUOB(FLEC,FLEC,OBX,OBY,0,NUMOBJ,0)
               KK = PILE(NUMBER)
               XMIM(NUMBER,KK) = XMIM(NUMBER,KK) - OBX
               XMAM(NUMBER,KK) = XMAM(NUMBER,KK) + OBX
               YMIM(NUMBER,KK) = YMIM(NUMBER,KK) - OBY
               YMAM(NUMBER,KK) = YMAM(NUMBER,KK) + OBY
             ENDIF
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
