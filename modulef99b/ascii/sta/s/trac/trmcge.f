      SUBROUTINE TRMCGE(M,MAI2,MAI3,NELE,MAIB,MAIC,MAIK,COOR4,COORN,
     +            MAIL,IOPTRA,TARET,LARET,COOB,INDIC,VALEUR,NUMERO,
     +            SPECTR,VALIMP,COLIMP,ADRENO)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : APPEL DU TRACE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  NUMERO : NUMERO DU MAILLAGE ( 1 A 10 ) A TRACE
C  MAI2,COOR4 ET COOB,MAIL : POUR CE CAS
C  TARET(4:LARET) : TABLEAUX DES ARETES
C  SPECTR : OPTION DE SPECTR POUR LES ISOVALEURS
C  ADRENO : TABLEAU QUI POINTE SUR LE PREMIER NOEUD DE CHAQUE TYPE
C           D'ELEMENT DANS MAIK
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE      INRIA 1986
C  ...................................................................
      PARAMETER (NCOUP = 7,MAXISO=222)
      DIMENSION M(*),MAI2(*),MAI3(*),MAIB(*),MAIC(*),COOR4(*),
     +          COORN(*),MAIL(*),COOB(*),NELE(9),VALEUR(*),VALIMP(10)
      REAL MAIK(*)
      LOGICAL FCUR,LSHRNK,EXIST,EXISTM,CONANC
     +        ,LCUT,SOFTCO,EXISTD,MIXT,REMPLI,TRACFL,LVIDE
      CHARACTER*1 NEWCHA,TEXTE*40
      INTEGER TARET(4,LARET),COL(MAXISO),PILE,INDIC(*),SPECTR,
     +        COLIMP(0:10),FLENBR,CFAC,CCONT,ADRENO(*),COULRF
      DIMENSION IOPTRA(8)
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDES
C     MEMOIRE DE LA CHAINE 'STRING' POUR DEFDEV
      COMMON/COMTRC/STRING
      CHARACTER*72 STRING
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
      COMMON/ COMTRM /XMIM(10,5),XMAM(10,5),YMIM(10,5),YMAM(10,5),
     +                PILE(10),IDEP
      COMMON/ COMTRZ /IEZOOM,FFIL(40)
      COMMON/ COMCHA /IELEM,LINDIC,IEQUI,NEQUI,NDSMT,NDT,NTAB4,IFLEC,
     +                VALMIN,VALMAX,SHRINK,RAPORT,CMFLEC,VMIN,VMAX
      COMMON/ COUPES /IDFCOU,NBCOUP,NTYCOU(NCOUP),COUMIN(NCOUP),
     +        COUMAX(NCOUP),NDLCOU(NCOUP),COUPMI(NCOUP),COUPMA(NCOUP)
      COMMON/ MANFLE / COOFLE(6,100),FLENBR
      COMMON/ COMLOG / EXIST,EXISTM,EXISTD,CONANC,LCUT,MIXT,SOFTCO,
     +REMPLI,TRACFL,LVIDE(10)

      include 'key_board.ins'

C     ------------------------------------------------------------------
C     ------   DEFINITION DE LA FENETRE POUR LE DESSIN DE L'OBJET   ----
C     ------------------------------------------------------------------
      ILANG = IINFO('LANGUE')
      IMPRIM = IINFO('I')
      IOPTR2 = IOPTRA(2)
      IF (IOPTRA(2) .EQ. 4) THEN
         IOPTR1 = IOPTRA(1)
         IOPTRA(1) = 0
      ENDIF
    1 CONTINUE
      IFEN = 5
      IF ( IELEG .EQ. 1 ) IFEN = 1
      X1 = XMIF(IFEN)
      X2 = XMAF(IFEN)
      Y1 = YMIF(IFEN)
      Y2 = YMAF(IFEN)
      CALL FENTR2(X1,X2,Y1,Y2)
      CALL FENTRI(X1,X2,Y1,Y2)
      CALL THICK(0.01)
C     ------------------------------------------------------------------
C     ------   DEFINITION DU MASQUE                      ---------------
C     ------------------------------------------------------------------
      NUMMA = PILE(NUMERO)
      X1 = XMIM(NUMERO,NUMMA)
      X2 = XMAM(NUMERO,NUMMA)
      Y1 = YMIM(NUMERO,NUMMA)
      Y2 = YMAM(NUMERO,NUMMA)
      CALL MASQU2(X1,X2,Y1,Y2)
      CALL MASQUI(X1,X2,Y1,Y2)
C     ------   TRACE DES NUMEROS :
      IEN = IOPTRA(3)
      ITY = IOPTRA(4)
      IELEGS = IELEG
      IF ( IEZOOM .EQ. 2  .OR.  IEZOOM .EQ. 4 ) THEN
         IELEG = 0
      END IF
C     ------------------------------------------------------------------
C     -----------   LES DIFFERENTS TYPES DE TRACES           -----------
C     ------------------------------------------------------------------
C     ------   MAILLAGE SEUL   ------
C     ------   TYPE DE TRAIT :
      IF ( IOPTRA(2) .EQ. 2 ) THEN
C           ---  ISOVALEURS   -----------------------------------------
            ITRAIT = IOPTRA(6)
            IMARQ  = IOPTRA(7)
            LSHRNK = .FALSE.
            IF (IOPTRA(1) .EQ. 4) LSHRNK = .TRUE.
            CALL TRMCIS(M,MAI2,MAI3,MAIB,MAIC,MAIL,COOR4,COOB,IELEM,
     +             INDIC,LINDIC,IEQUI,COL,VALEUR,NEQUI,ITRAIT,IMARQ,
     +             SPECTR,LSHRNK,VALIMP,COLIMP,IOPTRA(8))
C     --- AFFICHAGE DES POINTAGES MANUELS
C     MODIF SALTEL POUR AVOIR UNE TAILLE PLUS PETITE ET ADAPTEE
      CALL INQFNT(XMI,XMA,YMI,YMA)
      CALL DRW3TX((YMA-YMI)*0.0125,0.,0)
      DO 220 I = 1 , FLENBR
         X = COOFLE(1,I)
         Y = COOFLE(2,I)
         LONG = NINT( COOFLE(4,I) )
C         WRITE ( TEXTE , '(G10.4)' ) COOFLE(5,I)
         CALL ENCOD(DBLE(COOFLE(5,I)),1.D-5,TEXTE,LONG)
         INDICE = NINT(COOFLE(6,I))
         ICOL =COULRF(INDICE)
         IF (INDICE .EQ. 0) ICOL =0
         CALL LIGH3( -1 ,-1 , ICOL )
         CALL TXT2D(TEXTE,LONG,X,Y)
  220 CONTINUE
      CALL LIGH3( -1 ,-1 , COULRF(-1))
      IF ( SPECTR .EQ. -1000 ) RETURN
      ENDIF
      ITRAIT = IOPTRA(5)
      IF ( IOPTRA(1) .NE. 0 ) THEN
C     ------   MAILLAGE SEUL    ---------------------------------------
         IF ( IOPTRA(1) .NE. 4 ) THEN
C        --- TRIANGULATION (1) CONTOUR (2) FRONTIERES REFERENCEES (3) :
            ITRAC = IOPTRA(1)
            CALL TRMCTR(M,MAI2,MAI3,MAIC,MAIK,MAIL,COOR4,
     +                  TARET,LARET,IEN,ITY,ITRAC,ITRAIT,ADRENO)
         ELSE
C            ---   TRACE D'UN SHRINK :
            CALL TRMCSH(M,MAI2,MAI3,MAIC,MAIK,MAIL,COOR4,TARET,
     +                  LARET,SHRINK,IEN,ITY,ITRAIT,ADRENO)
         END IF
      END IF
C
      IF ( IOPTRA(2) .NE. 0 ) THEN
         IF ( IOPTRA(2) .EQ. 1 ) THEN
C           ---   DEFORME   -------------------------------------------
            IF (IOPTRA(7) .NE. 0) THEN
              ITRAC  = IOPTRA(7)
              ITRAIT = IOPTRA(6)
              IENS = 0
              IF ( ITRAC .NE. 4 ) THEN
               CALL TRMCTR(M,MAI2,MAI3,MAIC,MAIK,MAIL,COOB,
     +                     TARET,LARET,IENS,ITY,ITRAC,ITRAIT,ADRENO)
              ELSE
C              ---   TRACE D'UN SHRINK :
               CALL TRMCSH(M,MAI2,MAI3,MAIC,MAIK,MAIL,COOB,TARET,
     +                     LARET,SHRINK,IENS,ITY,ITRAIT,ADRENO)
              END IF
            END IF
         ELSE IF ( IOPTRA(2) .EQ. 3 ) THEN
C           ---  VITESSES     -----------------------------------------
            NOE  = MAI3(2)
            ITRAIT = IOPTRA(6)
            IF ( TRACFL) CALL TRMCVI(M,COORN,COOB,NOE,ITRAIT)
            IF (FLENBR .NE. 0) THEN
              NUMFEN = 0
              NUMASQ = 0
              CALL TRFENE(XFIN,XFAX,YFIN,YFAX,NUMFEN)
              CALL TRMASQ(XMIN,XMAX,YMIN,YMAX,NUMASQ)
C              ECHELC = (XMAX-XMIN)*CMFLEC /((XFAX-XFIN)*VALMAX)
              DISTF =  (XMAX-XMIN)*VMIN /(XFAX-XFIN)
C             DEFINITION DES CARACTERISTIQUES DU TRACE
              CALL THICK(0.01)
              DO 320 I = 1 , FLENBR
               X  = COOFLE(1,I)
               Y = COOFLE(2,I)
               V1 = COOFLE(3,I)
               V2 = COOFLE(4,I)
               CFAC = NINT(COOFLE(5,I))
               CFAC = COULRF(CFAC)
               ICONT1 =  NINT(COOFLE(6,I))
               CCONT = COULRF(ICONT1)
               IF (ICONT1 .EQ. 0) CCONT = 0
               DIST = SQRT(V1**2+V2**2)
              CALL TRAFLE(X,Y,DIST,V1,V2,CFAC,CCONT,IFLEC,DISTF)
  320       CONTINUE
          ENDIF
         ELSE IF ( IOPTRA(2) .EQ. 5 ) THEN
C           ---  FLUX     -----------------------------------------
            NOE  = MAI3(2)
            NE   = MAI3(1)
            ITRAIT = IOPTRA(6)
            CALL TRMCFL(M,COOR4,COOB,NOE,NE,MAI2,MAIC,MAIK,MAIL,
     +                  ITRAIT,ADRENO,INDIC)
         ELSE IF ( ABS(IOPTRA(2)) .EQ. 4 ) THEN
           IF (IOPTRA(2) .EQ. -4) THEN
              IOPTRA(2) = 4
           ELSE
C           ---  COUPES       -----------------------------------------
C
             LEGEND = 0
   69        CONTINUE
             CALL THICK(0.01)
             DO 10 I = 1 ,NBCOUP
               IADRES = 6 * NEQUI + 1 + 3*(I-1)*NEQUI
               CALL TRMCOU(COOB,COOB(IADRES),NEQUI,VALEUR,
     +          COUMIN(I),COUMAX(I),I,NBCOUP,I-1,COUPMI(I),COUPMA(I),
     +          LEGEND)
   10        CONTINUE
C
C     ------   EPAISSEUR DU TRAIT                       ------
            CALL THICK(0.5)
C     ------   TRACE DU CADRE DE LA ZONE DU DESSIN      ------
C        COULEUR DES LIMITS
           CALL LIGH3(-1,-1,COULRF(-2))
           CALL LIMITS(0)
           CALL THICK(0.01)
           CALL TRCOLE(IOPTRA)
C
C    TRAITEMENT EN BATCH IDFCOU = -1
           IF (IDFCOU .EQ. -1) THEN
             IOPTRA(2) = -400
             GOTO 12
           ENDIF
           CALL INQCUR(FCUR) 
   68      CONTINUE
           IF(FCUR)THEN
C         ENTREES POSSIBLES SUR LE DEVICE
C         !!!  SI GETXYC NE MARCHE PAS ( PAS DE SOURIS ) :
C              UTILISER NEW A LA PLACE DE NEWCHA       !!!
C              CALL LIBENT(NEW)
             CALL GETXYC(X1,Y1,NEWCHA)
             IF ( NEWCHA .EQ. '?' ) THEN  
                CALL TRMENU('TRMCXX CO ',IOPTRA(2))
                GO TO 68
             ELSE IF ( NEWCHA .EQ. '0' ) THEN
C            --- FINIR  ---------------------------------------------
                CALL CLEAN
                IOPTRA(2) = -40
                RETURN
             ELSE IF ( NEWCHA .EQ. '4' .OR.NEWCHA.EQ.REDRAW ) THEN  
                CALL CLEAN
                GO TO 69
             ELSEIF(NEWCHA.EQ.RESIZE)THEN
               GOTO 68
             ELSE IF ( NEWCHA .EQ. '5' ) THEN
C            --- STOP  ---------------------------------------------
                CALL CLEAN
                IOPTRA(2) = -400
                RETURN
             ELSE IF ( NEWCHA .EQ. '1' ) THEN
C            --- NOUVELLE COUPE   ------------------------------------
                CALL CLEAN
                IDFCOU = 0
                IOPTRA(1) = IOPTR1
                IOPTRA(2) = -4
                GOTO 1
             ELSE IF ( NEWCHA .EQ. '8' ) THEN
C            --- SOFT COPY   ---------------------------------------
C            SAUVETAGE DU CONTEXTE
                CALL TRSAUV
                CALL DEBSFT(ITERM,IPAR,IPAR(7),STRING)
C            NOUVEAU CONTEXTE
C            INQUIRE SI INPUT SUR CE DEVICE
                CALL INICOL
                CALL CLIP(.TRUE.)
                CALL TRNOFE(IELEG)
                LEGEND = -1
                CALL THICK(0.01)
                DO 30 I = 1 ,NBCOUP
                  IADRES = 6 * NEQUI + 1 + 3*(I-1)*NEQUI
                  CALL TRMCOU(COOB,COOB(IADRES),NEQUI,VALEUR,
     +            COUMIN(I),COUMAX(I),I,NBCOUP,I-1,COUPMI(I),COUPMA(I),
     +            LEGEND)
   30           CONTINUE
                CALL THICK(0.5)
                CALL LIGH3(-1,-1,COULRF(-2))
                CALL LIMITS(0)
                CALL THICK(0.01)
                CALL TRCOLE(IOPTRA)
                CALL DSPLAY(0)
C           RESTAURATION DU CONTEXTE DE DEPART
                CALL FINSFT(ITERM,IPAR,IPAR(7),STRING)
                CALL TRREST
C           INQUIRE SI INPUT SUR CE DEVICE
                CALL INQCUR(FCUR)
C           INITIALISATION DES INDICES DES COULEURS
                CALL INICOL
                CALL CLIP(.TRUE.)
                CALL TRNOFE(IELEG)
                GO TO 69
             ELSE IF (NEWCHA .EQ. '9') THEN
C            ---   HARDCOPY DE L'ECRAN  -----------------------------
               CALL HARDCP(0,0)
               CALL BIP(1)
               GOTO 69
             ELSE
C            --- ERREUR DE CHOIX   ----------------------------------
             IF ( ILANG .EQ. 1 ) THEN
                WRITE (IMPRIM,*) 'CHOICE NOT AVAILABLE     ! '
     +              ,ICHAR(NEWCHA),NEWCHA
             ELSE
                WRITE (IMPRIM,*) 'MAUVAIS CHOIX RECOMMENCEZ! '
     +              ,ICHAR(NEWCHA),NEWCHA
             END IF
                GOTO 68
             ENDIF
C       PERIPHERIQUE NON CONFORME
           ELSE
              RETURN
           ENDIF
         ENDIF
       ENDIF
      END IF
   12 CONTINUE
C     ------   EPAISSEUR DU TRAIT                       ------
      CALL THICK(0.5)
C     ------   TRACE DU CADRE DE LA ZONE DU DESSIN      ------
      IF ( IEZOOM .NE. 2  .AND.  IEZOOM .NE. 4 )THEN
C        COULEUR DES LIMITS
         CALL LIGH3(-1,-1,COULRF(-2))
         CALL LIMITS(0)
      ENDIF
      CALL THICK(0.01)
C     -----------      LEGENDE      ------------------------------------
      IF ( IELEG .EQ. 0 ) THEN
         IOPTRA(2) = IOPTR2
         IELEG = IELEGS
         RETURN
      END IF
      IELEG = IELEGS
      CALL THICK(0.01)
      ILEG = 1
      CALL TRMCLE(IOPTRA,MAI2,MAI3,COL,VALEUR,NELE,ILEG,IEN,LARET)
      ILEG = 2
      CALL TRMCLE(IOPTRA,MAI2,MAI3,COL,VALEUR,NELE,ILEG,IEN,LARET)
      IOPTRA(2) = IOPTR2
      END
