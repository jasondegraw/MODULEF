      SUBROUTINE TRISO3(M,AM,IPAS,NFNOPO,NINOPO,NFB,NIB,DEFCOU,IOPTRA,
     +                  IEQUI,NEQUI,VALEUR,NSD)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :     MODULE PRINCIPAL DU TRACE DE COURBES A ISO-VALEURS DANS
C  ---       UNE SECTION PLANE D'UN MAILLAGE 3D
C ......................................................................
C  PROGRAMMEURS : MEDIONI JEAN-LUC RNUR (DSCIT) 6 DECEMBRE 1985
C                 GROS YVES        RNUR (DMPB)    FEVRIER  1986
C ......................................................................
C  LES PARAMETRES EN ENTREE :
C  ------------------------
C  M,AM  : SUPER TABLEAU MODULEF
C  NFNOPO : NUMERO DU FICHIER DE LA S.D NOPO
C  NFB    : NUMERO DU FICHIER DE LA S.D B
C  DEFCOU(4) : LE PLAN DE COUPE
C  IOPTRA(1:8) : OPTIONS DE TRACE
C ......................................................................
      DIMENSION M(*),AM(*),NCB(16),NCNOPO(19),NSD(*)
      DIMENSION DEFCOU(4),IOPTRA(8),PTM(4),VALEUR(*)
      CHARACTER*1 NEWCHA,OUINON*4,TEXTE*30
      LOGICAL ITEST,ISORT,FFAC,FCUR
      INTEGER PILE
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDI23
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XMIO(10),XMAO(10),
     +                YMIO(10),YMAO(10),ZMIO(10),ZMAO(10)
      COMMON/ COMTRZ /IEZOOM,FFIL(40)
      COMMON/ COMTRM /XMIM(10,5),XMAM(10,5),YMIM(10,5),YMAM(10,5),
     +                PILE(10),IDEP
C      COMMON DES S.D.
      COMMON/ALB/NEB,NB0,IAB0,LB0,
     +  NB1,IAB1,LB1,NB2,IAB2,LB2,NB3,IAB3,LB3,NB4,IAB4,LB4
      COMMON/ALNOPO/NENOPO,NNOP0,IANOP0,LNOP0,NNOP1,IANOP1,LNOP1,
     +                     NNOP2,IANOP2,LNOP2,NNOP3,IANOP3,LNOP3,
     +                     NNOP4,IANOP4,LNOP4,NNOP5,IANOP5,LNOP5
      EQUIVALENCE (NENOPO,NCNOPO(1)),(NEB,NCB(1))
C     MATRICES DE CHANGEMENT DE REPERE .
      DIMENSION AREP(3,3) , BREP(3)
      DATA LGNOPO , LGB / 19 , 16 /
      DATA EPS / 1.E-5  /
 1002 FORMAT(' ** WARNING TRISO3 : CE PAS N''EXISTE PAS DANS LA S.D. B'/
     +       ' ON PREND LE PLUS GRAND PAS DE TEMPS : ',I5)
 1004 FORMAT(' %% ERREUR TRISO3 : ',A)
 1005 FORMAT(' %% ERREUR TRISO3 : EQUATION DU PLAN ERRONE ')
 1009 FORMAT(' %% ERREUR TRISO3 : PB D''ALLOCATION ')
C
      ILANG = IINFO('LANGUE')
      IMPRIM = IINFO('I')
      CALL CLEAN
      IF ( IPAS .EQ. 1 ) THEN
         CALL INQCUR(FCUR)
         CALL INQFAC(FFAC)
         CALL INICOL
         CALL CLIP(.TRUE.)
      ELSE
         CALL INQCUR(FCUR)
         CALL INQFAC(FFAC)
      END IF
C
      PTM(1) = DEFCOU(1)
      PTM(2) = DEFCOU(2)
      PTM(3) = DEFCOU(3)
      PTM(4) = DEFCOU(4)
C     ------   RECUPERATION DES STRUCTURES DE DONNEES NOPO ET B   ---
      CALL SDREST(M,'NOPO',NFNOPO,NINOPO,NCNOPO,LGNOPO,NSNOPO,ISNOPO)
      CALL SDREST(M,'B   ',NFB,NIB,NCB,LGB,NSB,ISB)
C
      NDIM   = M( IANOP2 )
      IF ( NDIM .NE. 3 ) THEN
         WRITE( IMPRIM , 1004 ) ' NDIM .NE. 3 '
         RETURN
      END IF
      NMAXSD = M(IANOP2 + 2)
      NCOPNP = M(IANOP2 + 3)
      IF ( NCOPNP .NE. 1 ) THEN
         WRITE( IMPRIM , 1004 ) ' NCOPNP .NE. 1 '
         RETURN
      END IF
      NBREL  = M(IANOP2 + 4)
      NOMAX  = M(IANOP2 + 14)
      NTYP   = M(IANOP2 + 22)
C     ------   ALLOCATION DES TABLEAUX DANS LE SUPER-TABL. M   ------
      IADRE = 0
      CALL READRE( 2 ,'APPL', IAAPPL , NOMAX , M , IRET )
      IADRE = IRET + IADRE
      NLONG = 2 * (NOMAX + NBREL)
      CALL READRE( 2 ,'CNOD', IACNOD , NLONG , M , IRET )
      IADRE = IRET + IADRE
      LONG5 = LNOP5
      CALL READRE( 1 ,'CSEF', IACSEF , LONG5 , M , IRET )
      IADRE = IRET + IADRE
      NLONG = 2 * 2  * NOMAX
      CALL READRE( 1 ,'IARE', IAIARE , NLONG , M , IRET )
      IADRE = IRET + IADRE
      NLONG = NBREL
      CALL READRE( 1 ,'IFAU', IAIFAU , NLONG , M , IRET )
      IADRE = IRET + IADRE
      NLONG = NOMAX + NBREL
      CALL READRE( 2 ,'CVAL', IACVAL , NLONG , M , IRET )
      IADRE = IRET + IADRE
C          POUR UN PROBLEME NON EVOLUTIF CE TABLEAU N'EXISTE PAS
      NTASD  = M( IAB0 + 31)
      IF (NTASD .GT. 0) THEN
         NTEMPS = M( IAB1 + 2 )
         NLONG = NTEMPS
         CALL READRE( 2 ,'VX  ', IAVX , NLONG , M , IRET )
         IADRE = IRET + IADRE
      END IF
      NLONG = 3 * 6 * NBREL
      CALL READRE( 1 ,'ITRI', IAITRI , NLONG , M , IRET )
      IADRE = IRET + IADRE
      NLONG =  6 * NBREL
      CALL READRE( 1 ,'ISD ', IAISD , NLONG , M , IRET )
      IADRE = IRET + IADRE
      IF ( IADRE .NE. 0 ) THEN
         WRITE( IMPRIM , 1009 )
         STOP
      END IF
C     ---   INITIALISATION DU TABLEAU VX A PARTIR DU TABLEAU 1 ASSOCIE
C           A LA S.D. B ( HYPOTHESE D'UN PROBLEME EVOLUTIF )
      IF ( NTASD .GT. 0 )
     +    CALL RTAB1B ( M , M(IAB1) , M(IAVX) , NOMT , TMIN , TMAX )
C     ------   REALISATION D'UNE SECTION   ------
    1 CONTINUE
C     ---    NORMALISATION DU VECTEUR NORMAL AU PLAN   ---
C          ET ORIENTATION SUIVANT LE PLUS 'GRAND' VECTEUR
      ANORM = SQRT( PTM(1)**2 + PTM(2)**2 + PTM(3)**2 )
      IF ( ANORM .LT. EPS ) THEN
         WRITE (IMPRIM,1005)
         GOTO 1
      ELSE
         PTM(1) = PTM(1) / ANORM
         PTM(2) = PTM(2) / ANORM
         PTM(3) = PTM(3) / ANORM
         PTM(4) = PTM(4) / ANORM
C
         IF ( ABS(PTM(1)) .LE. ABS(PTM(2)) ) THEN
            IF ( ABS(PTM(2)) .LE. ABS(PTM(3)) ) THEN
               SIGNE = SIGN(1.,PTM(3))
            ELSE
               SIGNE = SIGN(1.,PTM(2))
            END IF
         ELSE
            IF ( ABS(PTM(1)) .LE. ABS(PTM(3)) ) THEN
               SIGNE = SIGN(1.,PTM(3))
            ELSE
               SIGNE = SIGN(1.,PTM(1))
            END IF
         END IF
C
         IF ( SIGNE .EQ. -1. ) THEN
             PTM(1) = -PTM(1)
             PTM(2) = -PTM(2)
             PTM(3) = -PTM(3)
             PTM(4) = -PTM(4)
         END IF
      END IF
C     ---  RECHERCHE DU REPERE (O',I',J',K') LIE AU PLAN PTM TEL QUE
C          O' SOIT DANS LE PLAN ET K' SOIT NORMAL AU PLAN
C          ( O' PROJECTION DU PT (0,0,0) DANS PTM / A K' DE COORD. PTM )
C          LA TRANSFORMATION A LA FORME : M/R' = AREP * (M/R - BREP)
         CALL CREPER ( PTM , EPS , AREP , BREP )
C    ---   CALCUL DE LA POSITION DES NOEUDS PAR RAPPORT AU PLAN   ---
C          STOCKAGE DE L'INFORMATION DANS 'APPL'
C          APPL(K) EST LA MESURE ALGEBRIQUE DE LA DISTANCE DU NOEUD K
C          AU PLAN PAR RAPPORT AU VECT. NORMAL (PTM(1),PTM(2),PTM(3))
C          APPL(K) = 0. => DIST. DU NOEUD K AU PLAN < A EPS
         CALL CNDPLN (M(IANOP4),M(IAAPPL),PTM,NOMAX,NTYP,EPS,NDIM)
C    ---   CREATION DU MAILLAGE 2D = TRACE DU MAILLAGE 3D SUR LE PLAN
C          CE MAILLAGE EST DEFINI A L'AIDE DE 3 TABLEAUX :
C          CSEF -> DESCRIPTION DES E.F. (MEME FORMAT QUE NOP5)
C          CNOD -> COORDONNEES DES SOMMETS EN 2D DU MAILLAGE
C          IFAU -> ADRESSE DANS NOP5 DE L'EF 3D ASSOCIE A UN POLYGONE 2D
C          IARE -> TABLEAU BIDIMENSIONNE CONTENANT LES NOEUDS DES
C                  ARETES 3D ASSOCIES A UN PT DU MAILLAGE 2D
         CALL CMAIPL( M(IAIFAU) , M(IACNOD) , M(IACSEF) , M(IAIARE) ,
     +           M(IAAPPL) , M , AREP , BREP , PTM , NE2D , NSOM2D )
C   -------------------------------------------------------------------
      CALL TRNOFE(IELEG)
      CALL TRCOMM(NSOM2D,M(IACNOD))
C
C        INITIALISATION DES VRAIES MASQUES
C
      CALL REMPMA(-1,IPAS)
      CALL TRNOMA(IELEG,-1)
C     ------   LE MAILLAGE DE LA TRACE   ------  
      CALL READRE(1,'KFLA',IAFLAG,NSOM2D,M,IRET)
      CALL READRE( 1 ,'SEF2', IAC2EF , LONG5 , M , IRET )
      CALL MAXTAM(M,IADRE,LONG)
      LONG = ( LONG - 10 ) / 6
      CALL READRE(1,'ARET',IARET,4*LONG,M,IRET)
      CALL READRE(1,'CRIT',ICRIT,2*LONG,M,IRET)
C     ------   TRACE DE CE MAILLAGE POUR CONTROLE   ------
      CALL PERNO5(M(IACSEF),M(IAC2EF),NE2D)
      IF ( IOPTRA(1) .EQ. 1 ) THEN
         ICHOIX = 0
         CALL DRAW3( IOPTRA(4) )
         CALL TNOPO2(IRET,M(IAC2EF),M(IACNOD),NCOPNP,NSOM2D,NE2D,
     +               ICHOIX,M(ICRIT),M(IARET),LONG,M(IAFLAG))
         IF ( IRET .EQ. 1 ) RETURN
      END IF
C     ------   TRACE DU CONTOUR SEUL   ------
      IF ( IOPTRA(1) .EQ. 2 ) THEN
         CALL CLEAN
         ICHOIX = 1
         CALL DRAW3( IOPTRA(4) )
         CALL TNOPO2(IRET,M(IAC2EF),M(IACNOD),NCOPNP,NSOM2D,NE2D,
     +               ICHOIX,M(ICRIT),M(IARET),LONG,M(IAFLAG))
         IF ( IRET .EQ. 1 ) RETURN
      END IF
C     ------   LAISSER LE MAILLAGE OU NON   ------
      IF ( IOPTRA(2) .EQ. 0 ) THEN
         IF ( ILANG .EQ. 1 ) THEN
            TEXTE = ' --  OTHER VIEW (YES-NO) ?'
         ELSE
            TEXTE = ' --  AUTRE VUE (OUI-NON) ?'
         END IF
         WRITE (IMPRIM,*) TEXTE
         CALL LIBENT(ICONT)
         IF ( ICONT .EQ. 0 ) GO TO 11
         CALL CLEAN
      END IF
C
      CALL TUER('SEF2',M)
      CALL TUER('KFLA',M)
      CALL TUER('ARET',M)
      CALL TUER('CRIT',M)
C
C     ---   DEFINITION DES SOUS-DOMAINES CONCERNES PAR LE TRACE   ---
C           ISD  -> TABLEAU INDIQUANT POUR CHAQUE TRIANGLE LE NUMERO
C                   DE SOUS-DOMAINE AUQUEL IL APPARTIENT
    2 CONTINUE
      IF ( IOPTRA(6) .EQ. 0 ) THEN
         NBRSD =  0
      ELSE
C        NBRSD = NBRE DE SOUS-DOMAINES A TRAITER ( TABLEAU NSD(*) ) --
         NBRSD = IOPTRA(6)
         IF( NBRSD .LT. 0 ) NBRSD = 1
      END IF
C        ---   CALCUL DES VALEURS AUX SOMMETS DU MAILLAGE 2D   ---
C              CVAL -> VALEUR EN UN POINT DU MAILLAGE 2D
    3 CONTINUE
C        ---    RECHERCHE DU PAS DE TEMPS A TRAITER   ---
         IF (NTASD .GT. 0) THEN
            ITEMP = IOPTRA(7)
            IF ( ITEMP .GT. NTEMPS .OR. ITEMP .LT. 1 ) THEN
               WRITE (IMPRIM,1002) NTEMPS
            ITEMP = NTEMPS
            END IF
C        ---   DATE OU L'ON EFFECTUE LE TRACE DES ISOVALEURS   ---
C            TEMPS = AM( IAVX + ITEMP - 1 )
         ELSE
C            TEMPS = 0
            ITEMP = 1
         END IF
C
C        ---   INTERPOLATION DES VALEURS AUX SOMMETS DU MAILLAGE 2D   --
C
         CALL CALVAL(ITEMP,M(IACVAL),M(IAIARE),M(IAAPPL),M,NSOM2D,NFB)
C
C        ---   TRIANGULARISATION DU MAILLAGE   ---
C              ITRI   -> DEFINITION DES TRIANGLES
C              NONO2D -> SOMMETS DU MAILLAGE 2D + CENTRES DE GRAVITE
C                        DES POLYGONES A PLUS DE TROIS COTES
C              CNOD & CVAL SONT COMPLETES PAR LES COORDONNEES ET LES
C                        VALEURS DE CES CENTRES DE GRAVITE
C
         CALL TRISOP(M(IACSEF),NE2D,NSOM2D,NONO2D,M(IACNOD),M(IACVAL),
     +               M(IAITRI),M(IAISD),NT2D,NBRSD,NSD)
C        ---   MIN ET MAX DE LA FONCTION A TRACER   ---
         CALL TRISMM(M(IACVAL),NONO2D,VALMIN,VALMAX)
C        ---   TRACE DES ISO-VALEURS   ---
         CALL ISOCOU(IEQUI,NEQUI,VALEUR,M(IACVAL),M(IACNOD),M(IAITRI),
     +                NT2D,M(IAISD) , NBRSD , NSD , 
     +                VALMIN,VALMAX,IOPTRA)
C
      IF ( IELEG .NE. 0 ) THEN
        ILEG = 1
        IEN  = 0
        CALL TRISLE(IOPTRA,DEFCOU,ILEG,IEN)
        ILEG = 2
        CALL TRISLE(IOPTRA,DEFCOU,ILEG,IEN)
      ENDIF
C
      IF (NTASD .GT. 0)  CALL TUER( 'VX  ' , M )
      CALL TUER( 'ITRI' , M )
      CALL TUER( 'APPL' , M )
      CALL TUER( 'CSEF' , M )
      CALL TUER( 'CNOD' , M )
      CALL TUER( 'IARE' , M )
      CALL TUER( 'IFAU' , M )
      CALL TUER( 'CVAL' , M )
      CALL TUER( 'ISD ' , M )
C
      ILEG = 3
      CALL TRISLE(IOPTRA,DEFCOU,ILEG,IEN)
      CALL DSPLAY(0)
C     ---   MENU    ---
   19 CONTINUE
      IF(FCUR)THEN
C         ENTREES POSSIBLES SUR LE DEVICE
C         !!!  SI GETXYC NE MARCHE PAS ( PAS DE SOURIS ) :
C              UTILISER NEW A LA PLACE DE NEWCHA       !!!
C              CALL LIBENT(NEW)
C          IMA = PILE(NUMBER)
          CALL GETXYC(X1,Y1,NEWCHA)
          IF ( NEWCHA .EQ. '0' ) THEN
C            --- FINIR  ---------------------------------------------
C             NEW = 0
             GO TO 11
          ELSE IF ( NEWCHA .EQ. '1' ) THEN
C            --- NOUVEAU TRACE   ------------------------------------
C             NEW    = 1
             IPAS   = 2
             IEZOOM = 0
             RETURN  
          ELSE IF ( NEWCHA .EQ. '9' ) THEN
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
   11 CALL ENDDEV(ABS(ITERM))
      IPAS = 4
      END
