      SUBROUTINE TRMACO(M,XM,DM,IPAS,NFMAIL,NIMAIL,NFCOOR,NICOOR,
     +                  NFB,NIB,IOPTRA,VALEUR,INDIC,SPECTR,VALIMP,
     +                  COLIMP)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DESSIN DES S.D MAIL ET COOR AVEC EVENTUELLEMENT UN CHAMP
C  ---   ( ISOVALEURS - VITESSES - ... )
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
C      IOPTRA(2)  : TYPE DE TRACE : 1 MAILLAGE ET DEFORME ( AVEC IOPTRA(
C                                   2 MAILLAGE ET ISOVALEURS ( ' )
C                                   3 MAILLAGE ET VITESSES   ( ' )
C                                   4 COUPE ( ' )
C                                   5 FLUX ( ' )
C      IOPTRA(3)  : TRACE DES NUMEROS
C                    0 : PAS DE NUMEROS
C                    1 : ELEMENTS             , 2 : POINTS
C                    3 : NOEUDS               , 4 : NOEUDS REFERENCES
C                    5 : SOUS-DOMAINE         , 6 : TOUTES REFERENCES
C                    7 : REFERENCES POINTS    , 8 : REFERENCES ARETES
C                    9 : REFERENCES FACES
C      IOPTRA(4)  : SELECTION DES NUMEROS DE REFERENCES OU S-D
C                    0 : TOUS LES NUMEROS
C                    N : LE NUMERO N SEULEMENT
C      IOPTRA(5)  : TYPE DE TRAIT POUR LE MAILLAGE INITIAL
C      IOPTRA(6)  : OPTION POUR DEFORMEE, ISOVALEURS, VITESSES ...
C      IOPTRA(7)  : OPTION POUR UN TRACE DE DEFORME ( CF IOPTRA(1) )
C      IOPTRA(8)  : OPTION POUR LE TRACE DES ISO
C                   = 0 ON TRACE AU TRAIT EN COULEUR SI POSSIBLE
C                   = -1 ON TRACE AU TRAIT EN COULEUR NON FOND
C                   =  1 ON REMPLI SI POSSIBLE (I.E NOMBRE DE COULEURS >
C  SHRINK : COEFFICIENT DE REDUCTION ( < 1. )
C  NFB,NIB,       : S.D. SOLUTION
C  SPECTR : CHOIX DU SPECTRE DE COULEURS POUR LES ISOVALEURS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE  B. MULLER E. SALTEL  INRIA 1987
C  ...................................................................
      PARAMETER (NCOUP = 7)
      DIMENSION M(*),IOPTRA(8),XM(*),NIMAIL(10),NFB(10),NIB(10),
     +          VALEUR(*),VALIMP(10)
      INTEGER PILE,NELE(9),INDIC(*),SPECTR,COLIMP(0:10),
     + FLENBR
      CHARACTER*8 DATE,DATES,KINFO*80,OUINON*4,TEXTE*30
      CHARACTER*1 NEWCHA,CAR
      DIMENSION NZMAIL(67),NZCOOR(16),NZB(16),IAMAIL(22)
      DOUBLE PRECISION DM(*)
      LOGICAL ITEST,ISORT,FCUR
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
      COMMON/ COUPES /IDFCOU,NBCOUP,NTYCOU(NCOUP),COUMIN(NCOUP),
     +        COUMAX(NCOUP),NDLCOU(NCOUP),COUPMI(NCOUP),COUPMA(NCOUP)
      COMMON/ MANFLE / COOFLE(6,100),FLENBR
          
C     SAUVETAGE DE IOPTRA POUR LE SOFTCOPY
      INTEGER SIOPTR(8)

      include 'key_board.ins'

C
  100 FORMAT(' %% ERREUR TRMACO : B EN ACCES DIRECT NON PROGRAMME ')
  200 FORMAT(' %% ERROR TRMACO : B IN DIRECT ACCES  NOT POSSIBLE ')
  410 FORMAT(' >> DERNIERE VALEUR ANNULEE .')
  411 FORMAT(' >> LAST VALUE CANCELED.')
  420 FORMAT(' >> ANNULATION DES VALEURS MANUELLES . ')
  421 FORMAT(' >> MANUAL VALUES CANCELED.')
  899 FORMAT(' ** ERREUR TRMACO : LA SOFTCOPIE N''A PAS ETE FAITE')
  900 FORMAT(' ** ERROR TRMACO  : CAN''T DO THE SOFTCOPIE')
      TEXTE  = ' '
      FLENBR = 0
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
      ENDIF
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
   31    CONTINUE
         DO 5 K=1,6
            NOMCRE(K) = M( IAMAIL(1) + 21 + K )
    5    CONTINUE
         NTYELM =M(IAMAIL(3) + 2)
         CALL TUER('IANO',M)
         CALL READRE(1,'IANO',IANO,NTYELM,M,NRET)
        DO 10 K = 0, NTYELM-1
          IADJ = M(IAMAIL(17)+K)
          M(IANO+K) =  M(IAMAIL(20) + IADJ) + 1
   10    CONTINUE
C        ---  RESTITUER LA SD COOR :
         CALL SDREST(M,'COOR',NFCOOR,NIVEAU,NZCOOR,16,NCCOOR,ICCOOR)
         IACOO2 = NZCOOR(9)
         IACOO4 = NZCOOR(15)
         NBLOC  = M(IACOO2 + 5)
         IF (NBLOC .NE. 1) THEN
            PRINT *, ' ERREUR TRMACO STOP NBLOC = ',NBLOC
            CALL ARRET (10)
         ENDIF
         READ(NFCOOR) LE , (M(IACOO4 + K -1) , K = 1 , LE)
C        ---  RESTITUER LA SD B SI BESOIN :
         IEB = IOPTRA(2)
         NFBKK = 0
         IF ( IEB .NE. 0 ) THEN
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
         IAN2 = IAMAIL(3)
         IAN3 = IAMAIL(4)
         IAN5 = IAMAIL(6)
         IAN6 = IAMAIL(7)
         IAN7 = IAMAIL(8)
         IAN8 = IAMAIL(9)
         IANB = IAMAIL(12)
         IANC = IAMAIL(13)
         IAND = IAMAIL(14)
         IANE = IAMAIL(15)
         IANG = IAMAIL(17)
         IANK = IAMAIL(21)
         IANJ = IAMAIL(20)
         IANL = IAMAIL(22)
         IAC4 = IACOO4
         CALL TRMCMM(M,M,NUMBER,M(IAN2),M(IAN3),M(IAN5),M(IAN6),M(IAN7),
     +        M(IAN8),M(IANB),M(IANC),M(IAND),M(IANE),M(IANG),M(IANJ),
     +        M(IANK),M(IAC4),M(IANL),IEB,NFBKK,M(IAB2),M(IAB4),M(IAB4),
     +        IACNB,IACONO)
C
C        INITIALISATION DES VRAIES MASQUES
C
         CALL REMPMA(LONGTA(NUMBER),IPAS)
C        ---   LES FENETRES :
         CALL TRNOFE(IELEG)
   18    CONTINUE
C        ---   LES MASQUES :
        IDEP1 = IDEP
        CALL TRNOMA(IELEG,LONGTA(NUMBER))
        IF (IOPTRA(2) .EQ. 5 .AND. IDEP1 .EQ. 1) THEN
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
C        ---   CONSTRUIRE LES ARETES ( SAUF SI ELLES EXISTENT ) :
         IF ( LONGTA(NUMBER) .EQ. - 1 ) THEN
            NCOPNP = M( IAMAIL(3) + 7 )
            NE     = M( IAMAIL(4) )
            NP     = M( IAMAIL(4) + 2 )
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
            CALL CONSAR(NE,NP,NCOPNP,NELE,M(IAMAIL(22)),M(IAMAIL(13)),
     +               M(ITRI),M(IAD),LONGUE,LAR,M(IAPO(NUMBER)),'MAIL')
            LARET(NUMBER) = LAR
            CALL TUER('XTRI',M)
            CALL READRE(1,OUINON,IAD,4*LAR,M,NRET)
            IARET(NUMBER) = IAD
C           ---   LE NOM DU TABLEAU DU NOMBRE DES ELEMENTS DE L'OBJET :
            WRITE (OUINON,'(A3,I1)') 'NE0',NUMBER-1
            CALL READRE(1,OUINON,IADE,9,M,NRET)
            IARDEP(NUMBER) = IADE
            CALL TRTATA(NELE,M(IADE),9)
         END IF
         IOPTR3 = IOPTRA(3)
         IOPTR1 = IOPTRA(1)
         IF (IOPTRA(2) .EQ. 4) THEN
           CALL INQCUR(FCUR)
           IF (  FCUR .AND. IDFCOU .EQ. 0)  IOPTRA(2) = -4
         ENDIF
   69    CONTINUE
         IAR = IARET(NUMBER)
         IADE = IARDEP(NUMBER)
         LAR = LARET(NUMBER)
    6    CONTINUE
         IANC = IAMAIL(13)
         IANK = IAMAIL(21)
C
C SI IOPTRA(2) = 4 : CAS D'UNE COUPE SI FCUR =VRAI ON TRACE LE MAILLAGE
C    SEUL : SI FCUR = FAUX ON TRACE LA COURBE SEULE
C        OU SI IDFCOU = 1 COUPE MANUELLE
         IF (IOPTRA(2) .EQ.2 .AND. IEQUI .EQ. 3) VALRES = VALEUR(2)
         CALL TRMCGE(M,M(IAN2),M(IAN3),M(IADE),M(IANB),M(IANC),M(IANK),
     +        M(IAC4),
     +        M(IACONO),M(IANL),IOPTRA,M(IAR),LAR,M(IACNB),INDIC,VALEUR,
     +        NUMBER,SPECTR,VALIMP,COLIMP,M(IANO))
      IF ( SPECTR .EQ. -1000 ) THEN
          SPECTR = 1
          RETURN
      ENDIF
         NDES = NDES + 1
         IOPTRA(1) = IOPTR1
         IOPTRA(3) = IOPTR3
C     ---   MENU :
      IEN  = 0
      ILEG = 3
      IF (IOPTRA(2) .EQ. -40) THEN
C           SORTIE FORCEE DES COUPES
C         NEW = 0
         IOPTRA(2) = 4
         RETURN
      ENDIF
      IF (IOPTRA(2) .EQ. -400) THEN
C           CHOIX DE LA FIN DANS LES COUPES
C         NEW = 0
         GOTO 11
      ENDIF
      IF ( IEZOOM.NE.2 .AND. IEZOOM.NE.4 ) THEN
        CALL TRMCLE(IOPTRA,M(IAN2),M(IAN3),M(IADE),M,M,ILEG
     +              ,IEN,LAR)
      ENDIF
      ISAVZ=IEZOOM
      IEZOOM = 0
      CALL DSPLAY(0)
      IF ( IDIR .EQ. 2 ) GO TO 11
      IF (IOPTRA(2) .EQ.2 .AND. IEQUI .EQ. 3) VALEUR(2) = VALRES
   19 CONTINUE
      IF(FCUR)THEN
C         ENTREES POSSIBLES SUR LE DEVICE
C         !!!  SI GETXYC NE MARCHE PAS ( PAS DE SOURIS ) :
C              UTILISER NEW A LA PLACE DE NEWCHA       !!!
C              CALL LIBENT(NEW)
          IMA = PILE(NUMBER)
          CALL GETXYC(X1,Y1,NEWCHA)
          IF ( NEWCHA .EQ. '?' ) THEN  
             CALL TRMENU('TRMCXX 2D ',IOPTRA(2))
             GO TO 19
          ELSE IF ( NEWCHA .EQ. '0' ) THEN
C            --- FINIR  ---------------------------------------------
C             NEW = 0
             GO TO 11
          ELSE IF ( NEWCHA .EQ. '1' ) THEN
C            --- NOUVEAU TRACE   ------------------------------------
             IF (IOPTRA(2) .EQ. -4) IOPTRA(2) = 4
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
          ELSE IF ( NEWCHA .EQ. '5' ) THEN
C            ---   ZOOM +    ----------------------------------------
             CALL ZOOMPL(X1,Y1,1)
C             NEW = 5
             GOTO 18
          ELSE IF ( NEWCHA .EQ. 'M' ) THEN
C            ---   ZOOM + MANUELLE   --------------------------------
             CALL ZOOMPL(X1,Y1,0)
C             NEW = 5
             GOTO 18
          ELSE IF ( NEWCHA .EQ. '6' ) THEN
C            ---   ZOOM -   -----------------------------------------
             CALL ZOOMMO(X1,Y1,IMA)
C             NEW = 6
             GOTO 18
          ELSE IF ( NEWCHA .EQ. '7'.OR. NEWCHA .EQ. 'S' .OR.
     +         NEWCHA .EQ. 'F' .OR. NEWCHA .EQ. 'X'
     +         .OR.NEWCHA.EQ.'W') THEN
             IF (IOPTRA(2) .EQ. 2 .OR. IOPTRA(2).EQ.3) THEN
               IPROB = 2
               IF ( IOPTRA(2) .EQ. 2 ) IPROB = 1
C               ---   VALEUR D'UNE ISOVALEUR   -----------------------
                  CALL TRMCVA(X1,Y1,NUMBER,M(IAN2),M(IAN3),M(IAC4),
     +                     M(IANB),M(IANC),M(IANL),M(IACNB),M(IACNB),
     +                     VALEUR,IER,NEWCHA,IPROB)
                GO TO 19
            ENDIF
             IF (ABS(IOPTRA(2)) .EQ.  4 .AND. NEWCHA .EQ. '7') THEN
C               ---   VALEUR D'UNE COUPE   -----------------------
C            CALL GETXY(X1,Y1)
              IOPTRA(2) = 4
C             CALL GETXY(X2,Y2)
              CALL GETXYC(X2,Y2,CAR)
              VALEUR(1) = X1
              VALEUR(2) = Y1
              VALEUR(3) = X2
              VALEUR(4) = Y2
              GOTO 69
             ENDIF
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
C             NEW = 8
             IEZOOM = ISAVZ
C            SAUVETAGE DU CONTEXTE
             DO 234 I=1,8
               SIOPTR(I)=IOPTRA(I)
 234         CONTINUE           
             CALL SOFOPE(ITERM,IPAR,IELEG)
             CALL TRNOMA(IELEG,LONGTA(NUMBER))
             IF (IOPTRA(2) .EQ. 5) THEN
               NUMOBJ = 0
              FLEC = MIN(2.,FLECHE)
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
              CALL TRMCGE(M,M(IAN2),M(IAN3),M(IADE),M(IANB),M(IANC),
     +        M(IANK),
     +        M(IAC4), M(IACONO),M(IANL),IOPTRA,M(IAR),LAR,M(IACNB),
     +        INDIC,VALEUR,NUMBER,SPECTR,VALIMP,COLIMP,M(IANO))
             IF ( SPECTR .EQ. -1000 ) THEN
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
            CALL TRMCLE(IOPTRA,M(IAN2),M(IAN3),M(IADE),M,M,ILEG
     +                 ,IEN,LAR)
            ILEG = 3
            IF ( IEZOOM.NE.2 .AND. IEZOOM.NE.4 )
     +          CALL TRMCLE(IOPTRA,M(IAN2),M(IAN3),M(IADE),M,M,
     +                     ILEG,IEN,LAR)
C            RESTAURATION DU CONTEXTE
  898        CALL SOFFIN(ITERM,IPAR,IELEG)
             DO 235 I=1,8
               IOPTRA(I)=SIOPTR(I)
 235         CONTINUE           
             CALL TRNOMA(IELEG,LONGTA(NUMBER))
            IF (IOPTRA(2) .EQ.2 .AND. IEQUI .EQ. 3) VALEUR(2) = VALRES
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
      IF ( IDIR .EQ. 1 ) RETURN
      IPAS = 4
      END
