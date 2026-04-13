      SUBROUTINE BAGEOM(M,XM,DM,NFNOPE,NINOPE,NFBE,NIBE,RAPPOR,CHRINK,
     +           MCAS,ITERM1,ITERM2,TAILLE,IOPTRA,WISEE,ELEWA,APER,
     +           ISELFA,INDNOE,COORNO)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : TRACE UN MAILLAGE 3D ( S.D. NOPO OU GEOM ) EN !!!! BATCH !!!!
C  ---     EVIDEMMENT LES POSSIBILITES DU MODULE SONT FAIBLES EN REGARD
C          DE CELLES OFFERTES PAR TRGEOM
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  -------------------
C  M,XM,DM   : LE SUPER TABLEAU
C  NF(NI)NOPE: LA S.D.E. NOPO OU GEOM
C  NF(NI)BE  : LA S.D.E. B      ( SI IOPTRA(2) =/ 0 )
C  RAPORT    : SI IOPTRA(2) =/ 0  RAPPORT D'AMPLIFICATION
C  SHRINK    : RAPPORT DE SHRINK SI IOPTRA(1 OU 2 ) = 4
C  NCAS      : CAS DE CHARGE DE LA S.D.E. B A VISUALISER
C  ITERM1,ITERM2 : LES PARAMETRES DEFINISSANT LE TERMINAL
C  TAILLE    : TAILLE DU DESSIN EN CM. OU 0. ( AUTO )
C  IOPTRA(6) : OPTION DE TRACE :
C       ------   CAS 3D ------
C       IOPTRA(1)  : TRACE DU MAILLAGE INITIAL ( PEAU ) :
C                 0 : RIEN ( VERIFICATION )
C                 1 : ARETES AVEC ELIMINATION DES COPLANAIRES
C               - 1 : IDEM SANS ELIMINATION
C                 2 : ARETES VISIBLES ( IDEM ) ,     - 2 : IDEM ( IDEM )
C                 3 : ARETES NON VISIBLES ( IDEM ) , - 3 : IDEM ( IDEM )
C                 4 : PEAU SHRINKEE ,        5 : PEAU VUE SHRINKEE
C                 6 : PEAU NON VUE SHRINKEE , 7 : TOUS LES ELEMENTS
C                 8 : TOUS LES ELEMENTS SHRINKES
C       IOPTRA(2) = IDEM A IOPTRA(1) SI DEFORMEE
C       IOPTRA(3) = 0 ( PAS DE NUMERO ) , 1 ( ELEMENTS ) , 2 ( POINTS )
C                   3 ( NOEUDS )        , 4 ( SOUS-DOMAINES ) ,
C                   5 ( REF. TOUS ), 6 ( REF. POINTS ), 7 ( REF. NOEUDS)
C                   8 ( REF. ARETES ) , 9 ( REF FACES )
C       IOPTRA(4) = 0 TOUS LES NUMEROS , N LE NUMERO N SEULEMENT
C       IOPTRA(5) = 0,1,2... TYPE DE TRAITS POUR LE MAILLAGE
C       IOPTRA(6) = IDEM A IOPTRA(5) POUR LA DEFORMEE
C  VISEE,ELEVA,OUVER : VISEE , ELEVATION ET OUVERTURE EN DEGRES
C           ISELFA  : ISELFA(1) = 0 ON DESSINNE TOUT LE MAILLAGE
C                               <>0 ON DESSINNE LES NFACES DE NUMEROS
C                                   COMPRISES DANS ISELFA(2:ISELFA(1))
C                     LA LIMITATION EST DE 1O NUMEROS
C           INDNOE   : > 0 NOMBRE DE NOEUDS
C                     0 NOEUDS ET POINTS COINCIDENT
C           COORNO  : COORDONNEES DES NOEUDS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P.L. GEORGE  INRIA 1987
C  ...................................................................
      CHARACTER*72 FICNOP,NOMNOP(10),FICB,NOMB(10),NOMCOO(10)
      CHARACTER*4 OUINON,CHAR4,TYPESD,IMPRES(11,2)*37,NUMALP*1
      LOGICAL ITEST,ISORT
      INTEGER PILE,ISELFA(*)
      DIMENSION NOPTRA(8),NZNOPO(19),NZGEOM(25),NZB(16),IOPTRA(6),
     +          NFB(10),NINOPO(10),NIB(10),POIOB(3),POIVU(3),
     +          NFCOOR(10),NICOOR(10),COORNO(*)
      DIMENSION M(*),XM(*)
      DOUBLE PRECISION DM(*)
      COMMON /TRAVA1/ NTITRE(20),IFIL(9),IMPRE,IMPLEC,INILEC,IFI
C     ******  COMMONS DE TRACE :
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDI23
C     MEMOIRE DE LA CHAINE 'STRING' POUR DEFDEV
      COMMON/COMTRC/STRING
      CHARACTER*72 STRING
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XFIL(60)
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
      COMMON/ COMTRM /XMIM(10,5),XMAM(10,5),YMIM(10,5),YMAM(10,5),
     +                PILE(10),IDEP
      COMMON/ COMTRZ /IEZOOM,XMIZ(10),XMAZ(10),YMIZ(10),YMAZ(10)
      COMMON/ COMTRT /IETAI,XMIT,XMAT,YMIT,YMAT
      COMMON/ CTRQNO /NUMNO,NUMB,NINOPO,NFCOOR,NICOOR,NFB,NIB,NOPTRA,
     +                NFICBE
      COMMON/ CTRQSD /NOMNOP,NOMB,NOMCOO
      COMMON/ COMTRG /IOPTVU(10,5),OBS(10,5,3),PVU(10,5,3),
     +                ALPHA(10,5),BETA(10,5),ANGVI(10,5),ANGEL(10,5),
     +                IVERTI(10,5),DMIN(10,5),DMAX(10,5)
      COMMON/ COMTGZ /IEZOM1,CUBE(2,3),PVUNEW(3),ALFNEW,BETNEW
C
  100 FORMAT(1X,78('&')/' MODULE BAGEOM : ',20A4/1X,78('&'))
  110 FORMAT(1X,78('&')/' FIN DU MODULE BAGEOM '/1X,78('&'))
  120 FORMAT(' FICHIER ET NIVEAU DE LA S.D.E. ',A4,' : ',I6,I6 )
  220 FORMAT(' FILE AND LEVEL OF THE I.D.S.   ',A4,' : ',I6,I6 )
  140 FORMAT(' FICHIER ET NIVEAU DE LA S.D.E. B    : ',I6,I6 )
  240 FORMAT(' FILE AND LEVEL OF THE I.D.S.   B    : ',I6,I6 )
  130 FORMAT(' TERMINAL                            : ',I6,I6 )
  210 FORMAT(1X,78('&')/' END OF MODULE BAGEOM '/1X,78('&'))
C
      IMPRIM = IINFO('I')
      ILANG = IINFO('LANGUE')
      IF ( IMPRE .GT. 0 ) THEN
         WRITE (IMPRIM,100) NTITRE
      END IF
C
      CALL SDLEC2(M,NFNOPE,'XTAB',IATAB,LTAB,TYPESD,NTAB,NINOPE)
      IF ( IMPRE .GT. 0 ) THEN
         IF ( ILANG .EQ. 1 ) THEN
            WRITE (IMPRIM,220) TYPESD,NFNOPE,NINOPE
         ELSE
            WRITE (IMPRIM,120) TYPESD,NFNOPE,NINOPE
         END IF
         IF ( IOPTRA(2) .NE. 0 ) THEN
            IF ( ILANG .EQ. 1 ) THEN
               WRITE (IMPRIM,240) NFBE,NIBE
            ELSE
               WRITE (IMPRIM,140) NFBE,NIBE
            END IF
         END IF
         WRITE (IMPRIM,130) ITERM1,ITERM2
      END IF
C
      IF ( TYPESD .EQ. 'NOPO' ) THEN
         CALL SDREST(M,'NOPO',NFNOPE,NINOPE,NZNOPO,19,NCNOPE,ICNOPE)
         IAN2 = M( ICNOPE + 8 )
         NDIM = M( IAN2 )
         IF ( NDIM .NE. 3 ) THEN
            CLOSE (NFNOPE)
            STOP
         END IF
         NCCF = 0
         CALL NOPGEO(M,NFNOPE,NINOPE,0,NINOPE,NCCF)
         CLOSE (NFNOPE)
      ELSE IF ( TYPESD .EQ. 'GEOM' ) THEN
         CALL SDREST(M,'GEOM',NFNOPE,NINOPE,NZGEOM,25,NCNOPE,ICNOPE)
         CLOSE ( NFNOPE)
      ELSE
         CLOSE ( NFNOPE)
         STOP
      END IF
C
C     ----------------------------------------------------------------
C     ------   INITIALISATION ( PREMIER PASSAGE )   ------------------
C     ----------------------------------------------------------------
      NBRESD = 1
      NUMNO  = 1
      NUMB   = 1
      NUMBER = 1
      NFICBE = 0
C     ---   INITIALISATIONS AUTOMATIQUES :
      DO 1 I=1,6
         NOPTRA(I) = IOPTRA(I)
    1 CONTINUE
      IELEG  = 1
      IEZOOM = 0
      IEZOM1 = IEZOOM
      RAPORT = RAPPOR
      SHRINK = CHRINK
      NCAS   = MCAS
      LUXE   = 0
      IVERT  = 3
      NTAB4 =  1
      DO 2 I=1,10
         NOMNOP(I) = ' '
         NOMB(I)   = ' '
         NFB(I)    = 0
         PILE(I)   = 0
         MODSD(I)  = 0
         IPAR(I)   = 0
    2 CONTINUE
C     ------   TYPE DU TERMINAL ET TAILLE   ------
      ITERM   = ITERM1
      IPAR(1) = ITERM2
      STRING=' '
      CALL DEFDEV(ITERM,IPAR,IPAR(7),STRING)
      IETAI   = 1
      IF ( TAILLE .EQ. 0. ) IETAI = 0
C
    3 CONTINUE
      ILANG  = IINFO('LANGUE')
      IMPRIM = IINFO('I')
      IDEP   = 1
      IPAS = - 2
C
      WRITE ( FICNOP, '(A23,I3)' ) 'S.D. MAILLAGE DE NIVEAU',NINOPE
      NOMNOP(NUMNO) = FICNOP
      NINOPO(NUMNO) = NINOPE
      IF ( NOPTRA(2) .NE. 0 ) THEN
         WRITE ( FICB, '(A19,I3)' )   'S.D. B    DE NIVEAU',NIBE
         NOMB(NUMB) = FICB
         NIB(NUMB)  = NIBE
      END IF
C
      IVERTI(NUMBER,1) = IVERT
      DMIN(NUMBER,1) = SQRT ( RINFO('PETIT') ) / 2.
      DMAX(NUMBER,1) = SQRT ( RINFO('GRAND') ) / 2.
      VISEE = WISEE
      ELEVA = ELEWA
      OUVER = APER
      IOPTVU(NUMBER,1) = 0
      PI = 3.1415926
      ANGVI(NUMBER,1) = PI * VISEE / 180.
      ANGEL(NUMBER,1) = PI * ELEVA / 180.
      ALPHA(NUMBER,1) = PI * OUVER / 180.
C
      NFNOP1 = 0
      CALL TRGEOM(M,M,M,IPAS,NFNOP1,NINOPO,
     +               NFB,NIB,NOPTRA,SHRINK,RAPORT,NTAB4,NCAS,ISELFA,
     +  INDNOE,COORNO)
      IF ( ILANG .EQ. 1 ) THEN
         IF (IMPRE .GT. 0) WRITE (IMPRIM,210)
      ELSE
         IF (IMPRE .GT. 0) WRITE (IMPRIM,110)
      END IF
      END
