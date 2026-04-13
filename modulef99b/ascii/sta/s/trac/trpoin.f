      SUBROUTINE TRPOIN(M,XM,IPAS,NFDATA,IOPTRA)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : A PARTIR DU FICHIER DATA ( ALIAS NFDATA) DE APNOPO ,
C  ---   POUR DESSINER LES POINTS GROSSIERS
C  PARAMETRES D ENTREE :
C  ---------------------
C  M,XM      : SUPER-TABLEAU DE TRAVAIL
C  IPAS      : COMPTEUR DE PASSAGE ( 1 AU PREMIER APPEL )
C  NFDATA    : LE FICHIER DATA CONTENANT LE MOT CLE POINTS
C  IOPTRA    : TRACE DES POINTS , OPTIONS :
C               0 : PAS DE TRACE
C               1 : POINTS SEULS ( UN SYMBOLE )
C               2 : POINTS AVEC LEURS NUMEROS
C               3 : POINTS AVEC LEURS REFERENCES
C               4 : LIGNES
C               5 : LIGNES AVEC LEURS NUMEROS
C               6 : LIGNES AVEC LEURS REFERENCES
C               7 : POINTS ET LIGNES
C               8 : POINTS ET LIGNES AVEC LEUR NUMEROS
C               9 : POINTS ET LIGNES AVEC LEUR REFERENCES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE      INRIA         1987
C                G. ARNAUD       LET POITIERS  1991
C  .....................................................................
      DIMENSION M(*),XM(*)
      INTEGER PILE,IBUF(1)
      CHARACTER*8 DATE,DATES,KINFO*80,OUINON*4,TEXTE*68,CHAR4*4,TITRE*80
      CHARACTER NEWCHA*1
      DIMENSION POSIT(3),DIRECR(3)
      LOGICAL ITEST,ISORT
      LOGICAL FFAC,FCUR,FONINT
      DIMENSION LLIGNE(10),ILIGNZ(10),ICENTZ(10),IRAISZ(10),IANOEL(10),
     1  ICOOLZ(10)
      SAVE LLIGNE,ILIGNZ,ICENTZ,IRAISZ,IANOEL,ICOOLZ
C      COMMON/ COMTAA /LLIGNE(10),ILIGNZ(10),IRAISZ(10),IANOEL(10)
C     +    ,ICOOLZ(10)
c      COMMON/TRAVA1/NTITRE(20),NDATE(2),NOMCRE(6),LONREE,IMPRE,IMPLEC,
c     +              IFILL(2)
      COMMON/TRAVA1/TITRE,NDATE(2),NOMCRE(6),LONREE,IMPRE,IMPLEC,
     +              IFILL(2)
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
      COMMON /COMCOU/ NCOU,IACOU,LCOU,NFSCRA,NBENR,LGCOU

      include 'key_board.ins'

C
      EXTERNAL FFRONT
C
C     FORMAT(' CONTINUER ?') VOIR A LA FIN ( TERMINAL IMPRIMANTE )
 1000 FORMAT(' %% ERREUR TRPOIN : CARTE POINT',I6,' NUMERO POINT =',I6,'
     + ERRONE'/)
 1001 FORMAT(' %% ERREUR TRPOIN : POINT',I6,' NON DONNE'/)
 1002 FORMAT(' IL Y A ',I6,' LIGNES ')
 1003 FORMAT(' %% ERREUR TRPOIN : POINTS NON TROUVES')
      TEXTE  = ' '
      IMPRIM = IINFO('IMPRIMANTE')
      ILANG  = IINFO('LANGUE')
      IEPOIN = 0
      NFSCRA = 0
      FONINT = .FALSE.
      IDIR   = 0
      IF ( IPAS .LT. 0 ) THEN
         IPAS = - IPAS
         IDIR = 1
      END IF
      CALL CLEAN
      IF ( IPAS .EQ. 1 ) THEN
C ----------------------------------------------------------------------
C        ++++++   INITIALISATION DU TRACE   ++++++
C ----------------------------------------------------------------------
C        INQUIRE SI EFFACEMENT SELECTIF
         CALL INQFAC(FFAC)
C        INQUIRE SI INPUT SUR CE DEVICE
         CALL INQCUR(FCUR)
C        INITIALISATION DES INDICES DES COULEURS
         CALL INICOL
         CALL CLIP(.TRUE.)
         DO 1 I=1,10
C           ---   REPERER LES FICHIERS DEJA TRAITES :
            LONGTA(I) = - 1
    1    CONTINUE
      ELSE
C        INQUIRE SI EFFACEMENT SELECTIF
         CALL INQFAC(FFAC)
C        INQUIRE SI INPUT SUR CE DEVICE
         CALL INQCUR(FCUR)
      END IF
C ----------------------------------------------------------------------
C     ---   RECUPERATION DE LA DATE DU JOUR :
C ----------------------------------------------------------------------
      DATES = KINFO('DATE')
      DATE = DATES(5:6)//'/'//DATES(3:4)//'/'//DATES(1:2)
      DO 2 K=1,2
         K1 = 4 * ( K - 1 ) + 1
         K2 = 4 * K
         NDATE(K) = ICHAR4( DATE(K1:K2) )
    2 CONTINUE
    3 CONTINUE
C **************************************************************
      IF ( LONGTA(NUMBER) .EQ. - 1 ) THEN
C        --- LECTURE D'UN MOT CLE SUR NFDATA   ---
         CALL LECTEU(NFDATA)
         CALL LIBMAJ(TITRE)
c         CALL LIBMAJ(TEXTE)
 2000    CALL LIBMAJ(TEXTE)
C
         IF ( TEXTE(1:3) .EQ. 'FIN' 
     +   .OR. TEXTE(1:3) .EQ. 'END' ) THEN 
             IF ( IEPOIN .EQ. 1 ) THEN
                GO TO 132
             ELSE
                GO TO 2000
             END IF
         ELSE IF ( TEXTE(1:4) .EQ. 'COUR' ) THEN
C ----------------------------------------------------------------------
C           MOT CLE 'COUR': DEFINITION DES COURBES CARCTERISTIQUES
C ----------------------------------------------------------------------
            CALL LIBENT(IMPR)
            FONINT = .TRUE.
            LCOMAX = 99
            IF ( NFSCRA .EQ. 0 ) THEN
              CALL FONINI(M,500+100*LCOMAX,ICODE)
              IF ( ICODE .GT. 0 ) GO TO 112
              NCOU  = ICHAR4(':COU')
              CALL READRE(1,':COU',IACOU,LCOMAX,M,IRET)
              DO 111 I = 1,LCOMAX
                 M(IACOU-1+I) = -1
  111         CONTINUE
              IMPOLD = IMPLEC
              IF ( IMPRE .GT. 2 ) IMPLEC = 1
              CALL TRUNIT(NFSCRA)
              CALL OUVRIS(NFSCRA,' ','SCRATCH,UNFORMATTED',0)
            END IF
            LCOU = LCOMAX
            CALL FONDEN(M,M(IACOU),LCOU,ICODE)
            IMPLEC = IMPOLD
            IF ( ICODE .EQ. 0 ) GO TO 2000
  112       STOP 'TRPOIN : COUR'
         ELSE IF ( TEXTE(1:4) .EQ. 'POIN' ) THEN
C ----------------------------------------------------------------------
C           MOT CLE 'POIN': DEFINITION DES POINTS CARACTERISTIQUES
C ----------------------------------------------------------------------
            CALL LIBENT(IMPRE)
            CALL LIBENT(NPOINT)
C           ---  ADRESSAGES           REFERENCE DES POINTS     ----
            WRITE (OUINON,'(A3,I1)') 'REF',NUMBER-1
            CALL READRE(1,OUINON,IANRPC,NPOINT,M,IRET)
            LARET(NUMBER)  = NPOINT
            IARDEP(NUMBER) = IANRPC
C                                                   COORDONNEES  --
            WRITE (OUINON,'(A3,I1)') 'XYP',NUMBER-1
            CALL READRE(2,OUINON,IACOOP,2*NPOINT,M,IRET)
            IARET(NUMBER) = IACOOP
C                                                   POINTEUR  -----
            CALL READRE(2,':POI',IAPPOI,NPOINT,M,IRET)
            DO 40 I=1,NPOINT
               M(IAPPOI + I - 1) = 0
   40       CONTINUE
C           ---   LECTURE DES NPOINT POINTS   ---
            IERR = 0
            DO 41 I=1,NPOINT
               CALL LIBENT(I1)
               CALL LIBENT(M(IANRPC-1+I1))
               CALL LIBRSP(XM(IACOOP+2*I1-2))
               CALL LIBRSP(XM(IACOOP+2*I1-1))
               M(IAPPOI+I1-1) = I1
               IF ( I1 .GT. 0  .AND.  I1 .LE. NPOINT ) GO TO 41
               WRITE (IMPRIM,1000) I,I1
               IERR = 1
   41       CONTINUE
C  CONTROLE DE LA DEFINITION DE TOUS LES POINTS ------------------------
            DO 42 I=1,NPOINT
               IF ( M(IAPPOI+I-1) .GT. 0 ) GO TO 42
                  IERR = 1
                  WRITE (IMPRIM,1001) I
   42       CONTINUE
            CALL TUER(':POI',M)
            IEPOIN = 1
            IF ( IERR .GT. 0 ) STOP
C          -------------------------------------------------------------
C           ---   CALCUL DES EXTREMA    ---
C
            XMIN =  RINFO('GRAND')
            YMIN =  XMIN
            XMAX =  - XMIN
            YMAX =  XMAX
            DO 43 J=1,NPOINT
               XMIN = MIN( XMIN,XM(IACOOP+2*J-2) )
               YMIN = MIN( YMIN,XM(IACOOP+2*J-1) )
               XMAX = MAX( XMAX,XM(IACOOP+2*J-2) )
               YMAX = MAX( YMAX,XM(IACOOP+2*J-1) )
   43      CONTINUE
C
            XMIO(NUMBER) = XMIN
            XMAO(NUMBER) = XMAX
            YMIO(NUMBER) = YMIN
            YMAO(NUMBER) = YMAX
            GOTO 2000
         ELSE IF ( TEXTE(1:4) .EQ. 'LIGN' ) THEN
C ----------------------------------------------------------------------
C           MOT CLE 'LIGN': DEFINITION DES LIGNES CARACTERISTIQUES
C ----------------------------------------------------------------------
            IF ( IEPOIN .NE. 1 ) GO TO 131
            CALL LIBENT(IMPRE)
            CALL LIBENT(NLDM)
            LLIGNE(NUMBER) = NLDM
            IF ( IMPRE .GT. 1 ) WRITE (IMPRIM,1002) NLDM
C    ----------  ADRESSAGES ( DESCRIPTION , RAISON , INTERMEDIAIRES
C                                                   COORDONNEES ) --
C   -----------   DESCRIPTION  ----------------------------
            WRITE (OUINON,'(A3,I1)') ':LI',NUMBER-1
              CALL READRE(1,OUINON,IALIGN,5*NLDM,M,IRET)
              ILIGNZ(NUMBER) = IALIGN
C-----------------------
            WRITE (OUINON,'(A3,I1)') ':CLI',NUMBER-1
            CALL READRE(1,OUINON,ICENTR,NLDM,M,IRET)
              ICENTZ(NUMBER) = ICENTR
C   -----------   RAISON   --------------------------------
            WRITE (OUINON,'(A3,I1)') ':RA',NUMBER-1
              CALL READRE(2,OUINON,IARAIS,NLDM,M,IRET)
              IRAISZ(NUMBER) = IARAIS
C   -----------   INTERMEDIAIRES   ------------------------
          CALL MAXTAM(M,IAINT,LINT)
              WRITE (OUINON,'(A3,I1)') ':IN',NUMBER-1
              CALL READRE(1,OUINON,IAINT,LINT,M,IRET)
              CALL LIRLIG(M,NLDM,NMNOEL,NPOINT,M(IALIGN),M(IAINT),
     +                  LINT,M(IARAIS),M(ICENTR),NBRCOU)
              CALL READRE(1,OUINON,IAINT,LINT,M,IRET)
C   -----------   COORDONNEES   ---------------------------
            LCOOL  = 2 * NLDM * NMNOEL
              IANOEL(NUMBER) = NMNOEL
              WRITE (OUINON,'(A3,I1)') ':CO',NUMBER-1
              CALL READRE(1,OUINON,IACOOL,LCOOL,M,IRET)
              ICOOLZ(NUMBER) = IACOOL
C
            CALL COLIGN(M,NLDM,NMNOEL,NPOINT,M(IACOOP),M(IALIGN),
     +                  M(IAINT),M(IARAIS),M(IACOOL),M(ICENTR),
     +                  FONINT,FFRONT)
            WRITE (OUINON,'(A3,I1)') ':IN',NUMBER-1
            CALL TUER(OUINON,M)
            DO  45 J =1,NLDM
            INDX = IACOOL + 2* NMNOEL *(J-1)
             DO 44 JJ =1,M(IALIGN +5*(J-1))
               XMIN = MIN( XMIN,XM(INDX+2*JJ-2) )
               YMIN = MIN( YMIN,XM(INDX+2*JJ-1) )
               XMAX = MAX( XMAX,XM(INDX+2*JJ-2) )
               YMAX = MAX( YMAX,XM(INDX+2*JJ-1) )
   44      CONTINUE
   45      CONTINUE
            CALL LIBCOM('RETOUR')
               XMIO(NUMBER) = XMIN
               XMAO(NUMBER) = XMAX
               YMIO(NUMBER) = YMIN
               YMAO(NUMBER) = YMAX
         ELSE
            GO TO 2000
         END IF
      END IF
      GOTO 132
C     ERREUR
  131 WRITE (IMPRIM,1003)
      STOP
C ----------------------------------------------------------------------
C        INITIALISATION DES VRAIS MASQUES
C ----------------------------------------------------------------------
  132    CALL REMPMA(LONGTA(NUMBER),IPAS)
C     ---   LES FENETRES :
      CALL TRNOFE(IELEG)
   18 CONTINUE
C     ---   LES MASQUES :
         CALL TRNOMA(IELEG,LONGTA(NUMBER))
C
      IF ( LONGTA(NUMBER) .EQ. - 1 )  LONGTA(NUMBER) = IACOOP
C ----------------------------------------------------------------------
C -------  TRACE   -----------------------------------------------------
C ----------------------------------------------------------------------
    6 CONTINUE
      IAREF  = IARDEP(NUMBER)
      IACOO  = IARET(NUMBER)
      NPOINT = LARET(NUMBER)
      NLDM   = LLIGNE(NUMBER)
      IALIGN = ILIGNZ(NUMBER)
C      IACENT = ICENTZ(NUMBER)     OPTIM
C      IARAIS = IRAISZ(NUMBER)
      NMNOEL = IANOEL(NUMBER)
      IACOOL = ICOOLZ(NUMBER)
      CALL TRAPGE(M,M(IAREF), M(IACOO), NPOINT,
     +              M(IALIGN),M(IACOOL),NLDM,NMNOEL,
     +              IOPTRA,NUMBER)
      NDES = NDES + 1
C     ---   MENU :
      ILEG = 3
      IF ( IEZOOM.NE.2 .AND. IEZOOM.NE.4 )
     +                  CALL TRPOLE(ILEG,IOPTRA,NPOINT,NUMBER)
      ISAVZ=IEZOOM
      IEZOOM = 0
      CALL DSPLAY(0)
   19 CONTINUE
      IF(FCUR)THEN
C ----------------------------------------------------------------------
C         ENTREES POSSIBLES SUR LE DEVICE
C ----------------------------------------------------------------------
          IMA = PILE(NUMBER)
C         !!!  SI GETXYC NE MARCHE PAS ( PAS DE SOURIS ) :
C              UTILISER NEW A LA PLACE DE NEWCHA       !!!
C              CALL LIBENT(NEW)
          CALL GETXYC(X1,Y1,NEWCHA)
          IF ( NEWCHA .EQ. '?' ) THEN  
             CALL TRMENU('TRPOXX DA ',IOPTRA)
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
             GOTO 6
          ELSE IF ( NEWCHA .EQ. '3' ) THEN
C            ---  VUE PRECEDENTE (PULL)  ----------------------------
C             NEW = 3
             PILE(NUMBER) = PILE(NUMBER) - 1
             IF ( PILE(NUMBER) .LE. 0 ) THEN
                PILE(NUMBER) = 5
             END IF
             CALL CLEAN
             GOTO 6
          ELSE IF ( NEWCHA .EQ. '4' .OR.NEWCHA.EQ.REDRAW) THEN
C            --- RAFRAICHIR   ---------------------------------------
C             NEW = 4
             NDES = NDES - 1
             CALL CLEAN
             GOTO 6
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
C            ---   POSITION D'UN POINT  -----------------------------
C             NEW = 7
             CALL TRPOPO(X1,Y1,NUMBER,M(IACOO),NPOINT,IPOIN,IER)
             NDIM = 2
             XX = XM(IACOO - 1 + NDIM * IPOIN -1 )
             YY = XM(IACOO - 1 + NDIM * IPOIN    )
             CALL TXT2D('*',1,XX,YY)
             IF ( ILANG.EQ.1 ) THEN
                WRITE(IMPRIM,*) ' LOCATION    : ',XX,YY
             ELSE
                WRITE(IMPRIM,*) ' COORDONNEES : ',XX,YY
             END IF
             GO TO 19
          ELSE IF ( NEWCHA .EQ. '8' ) THEN
C            --- SOFT COPY   ---------------------------------------
C             NEW = 8
C            SAUVETAGE DU CONTEXTE
             CALL SOFOPE(ITERM,IPAR,IELEG)
             IEZOOM=ISAVZ
             CALL TRNOMA(IELEG,LONGTA(NUMBER))
             IAREF = IARDEP(NUMBER)
             IACOO = IARET(NUMBER)
             NPOINT = LARET(NUMBER)
C            AFFICHAGE
             CALL TRAPGE(M,M(IAREF), M(IACOO), NPOINT,
     +              M(IALIGN),M(IACOOL),NLDM,NMNOEL,
     +              IOPTRA,NUMBER)
             ILEG = 4
             CALL TRPOLE(ILEG,IOPTRA,NPOINT,NUMBER)
             ILEG = 3
             IF ( IEZOOM.NE.2 .AND. IEZOOM.NE.4 )
     +          CALL TRPOLE(ILEG,IOPTRA,NPOINT,NUMBER)
             IEZOOM = 0
             CALL SOFFIN(ITERM,IPAR,IELEG)
             CALL TRNOMA(IELEG,LONGTA(NUMBER))
             GO TO 6
          ELSE IF (NEWCHA .EQ. '9') THEN
C            --- HARD COPY   ---------------------------------------
C             NEW = 9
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
C ----------------------------------------------------------------------
C        PAS D'ENTREES POSSIBLES SUR LE DEVICE
C ----------------------------------------------------------------------
         IF ( ILANG .EQ. 1 ) THEN
            TEXTE = ' --  CONTINUE (YES-NO) ?  '
         ELSE
            TEXTE = ' --  CONTINUER (OUI-NON) ?'
         END IF
    9    WRITE ( IMPRIM,*) TEXTE
         CALL LIBMAJ(OUINON)
         CALL REPONS(OUINON,ITEST,ISORT)
         IF ( ISORT ) GO TO 9
         IF ( ITEST ) THEN
            IPAS = 2
            CALL CLEAN
            RETURN
         END IF
      END IF
C ----------------------------------------------------------------------
C     ******   FIN DES TRACES   ******
C ----------------------------------------------------------------------
   11 CALL ENDDEV(ABS(ITERM))
C     ------   TUER LES TABLEAUX UTILISES :
      DO 20 I=1,NBRESD
         WRITE (OUINON,'(A3,I1)') 'REF',I-1
         CALL TUER(OUINON,M)
         WRITE (OUINON,'(A3,I1)') 'XYP',I-1
         CALL TUER(OUINON,M)
   20 CONTINUE
      IF ( IDIR .EQ. 1 ) RETURN
      IPAS = 4
      END
