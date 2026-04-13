      SUBROUTINE TRNODI(M,XM,DM,NIVEAU,ITERM1,ITERM2,IOPT)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : APPEL DE TRNOPO ( DESSIN DE MAILLAGE 2D )
C  ---      OU DE TRGEOM ( DESSIN DE MAILLAGE 3D )
C        VIA APNOPO OU APNOP3
C  IN :
C  ---
C  M,XM,DM : LE SUPER TABLEAU
C  NIVEAU  : LE NIVEAU DE LA SD A DESSINER
C  IOPT    : OPTION DE TRACE ( CAS 3D )
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PL. GEORGE  E. SALTEL INRIA 1986 - 1987
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*72 FICNOP,NOMNOP(10),FICB,NOMB(10),NOMCOO(10)
      CHARACTER*4 OUINON,CHAR4,TYPESD,IMPRES(11,2)*37,NUMALP*1
      LOGICAL ITEST,ISORT
      INTEGER PILE
      DIMENSION NOPTRA(8),NZNOPO(19),NZGEOM(25),NZB(16),
     +          NFB(10),NINOPO(10),NIB(10),POIOB(3),POIVU(3),
     +          NFCOOR(10),NICOOR(10),ISELFA(10)
      DIMENSION M(*),XM(*)
      DOUBLE PRECISION DM(*)
      LOGICAL FFAC,FACFRO,FACVIS,SOFTCO,TRANSP,LTRAC,EXIST,EXISTM
     + ,TDIST,ALL,LCUT,EXISTD,MIXT,REMPLI,TRACFL,LVIDE,CONANC
      COMMON /TRAVA1/ IFIL(29),IMPRE,IMPLEC,INILEC,IFI
C     ******  COMMON POUR LE TRACE :
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDES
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
      COMMON/ COMVI1 / INAF2,INAFI,IAMAIL,IALITY,IALIPO,II12(7)
C     ****** CRITERE DE COPLANERITE
      COMMON/ COMEPS / EPS
C     ****** COMMON LOGIQUE
      COMMON/ COMLOG / EXIST,EXISTM,EXISTD,CONANC,LCUT,MIXT,SOFTCO,
     +REMPLI,TRACFL,LVIDE(10)
C
C     ----------------------------------------------------------------
C     ------   INITIALISATION ( PREMIER PASSAGE )   ------------------
C     ----------------------------------------------------------------
      NDES   = 0
      NBRESD = 1
      NUMB   = 1
      NUMBER = 1
      NFICBE = 0
C     ---   INITIALISATIONS AUTOMATIQUES :
      DO 1 I=1,6
         NOPTRA(I) = 0
    1 CONTINUE
      NOPTRA(1) = 1
      NOPTRA(5) = 0
      REMPLI = .TRUE.
      CONANC = .TRUE.
      EPS = 1.E-5
      IELEG  = 1
      IEZOOM = 0
      IEZOM1 = IEZOOM
      RAPORT = .001
      SHRINK = .8
      NCAS   = 1
      NTAB4   = 1
      LUXE   = 0
      IVERT  = 3
      DO 2 I=1,10
         NOMNOP(I) = ' '
         NOMB(I)   = ' '
         NFB(I)    = 0
         PILE(I)   = 0
         MODSD(I)  = 0
    2 CONTINUE
      IETAI = 0
C      ILANG  = IINFO('LANGUE')
C      IMPRIM = IINFO('I')  
      IDEP   = 1
C             -----------------------------------------------
C             -----------------------------------------------
C             ------      RECHERCHE DE LA SD NOPO      ------
C             -----------------------------------------------
C             ------------------------------------------------
      IPAS = - 1
      WRITE (FICNOP,'(A12,I3)') 'SD DE NIVEAU',NIVEAU
      NOMNOP(NUMBER) = FICNOP
      NFNOPO = 0
      CALL SDREST(M,'NOPO',NFNOPO,NIVEAU,NZNOPO,19,
     +               NCNOPO,IANOPO)
      NINOPO(NUMBER) = NIVEAU
C      IAN0 = M( IANOPO + 2 )   OPTIM
      IAN2 = M( IANOPO + 8 )
      NDIM = M( IAN2 )
C     ---   TRACE AUTOMATIQUE :
      ITERM = ITERM1
      CALL DEFDEV(-ABS(ITERM),IPAR,IPAR(7),STRING)
C
      IF ( NDIM .EQ. 2 ) THEN
         NOPTRA(1) = MAX(IOPT,1)
         NOPTRA(1) = MIN(4,NOPTRA(1))
         CALL TRNOPO(M,M,M,IPAS,NFNOPO,NINOPO,
     +               NFB,NIB,NOPTRA,SHRINK,RAPORT,NTAB4,NCAS)
      ELSE
         NOPTRA(1) = IOPT
         IF ( NOPTRA(1) .EQ. 0 ) NOPTRA(1) = -1
         IVERTI(NUMBER,1) = IVERT
         DMIN(NUMBER,1) = SQRT( RINFO('PETIT') ) * 2.
         DMAX(NUMBER,1) = SQRT( RINFO('GRAND') ) / 2.
         VISEE = 30.
         ELEVA = 30.
         OUVER = .5
         IOPTVU(NUMBER,1) = 0
         PI = 3.1415926
         ANGVI(NUMBER,1) = PI * VISEE / 180.
         ANGEL(NUMBER,1) = PI * ELEVA / 180.
         ALPHA(NUMBER,1) = PI * OUVER / 180.
         NCCF = 0
         CALL NOPGEO(M,NFNOPO,NIVEAU,0,NIVEAU,NCCF)
         INDNOE = 0
         ISELFA(1) = 0
         CALL TRGEOM(M,M,M,IPAS,NFNOPO,NINOPO,
     +              NFB,NIB,NOPTRA,SHRINK,RAPORT,NTAB4,NCAS,
     +              ISELFA,INDNOE,M)
      END IF
      CALL ENDDEV(ABS(ITERM))
      END
