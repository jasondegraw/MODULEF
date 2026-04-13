      SUBROUTINE BAPROF(M,XM,IDEFG1,ILEGE,LEGCU,LEGCU1,ISYMB,IBOITE,
     +      BOITE,ITERM1,IPARO,IPARI,TAILLE,ITRAIT,NFMAT,IPAS)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : TRACE UN PROFILE DE MATRICE ( S.D. MUA OU AMAT ) EN ! BATCH !
C  ---     EVIDEMMENT LES POSSIBILITES DU MODULE SONT FAIBLES EN REGARD
C          DE CELLES OFFERTES PAR TRAKOU
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  -------------------
C  M,XM   : LE SUPER TABLEAU
C  ITERM1,ITERM2 : LES PARAMETRES DEFINISSANT LE TERMINAL
C  TAILLE   : TAILLE DU DESSIN EN CM. OU 0. ( AUTO )
C  IDEFG1   : 1 MANUEL - 0 AUTOMATIQUE
C            EN AUTOMATIQUE NI LEGENDE NI EPAISSEUR NE SONT CONSIDERES
C  ILEGE    : LEGENDE AXES (1 : OUI , 0 : NON)
C  LEGCU    : LEGENDE DES COURBES (1 : OUI , 0 : NON)
C  LEGCU1   : LEGENDE DES COURBES ESI ILEGC=1
C  ITRAIT   : EPAISSEUR DU TRAIT
C  TAILLE   : TAILLE DU DESSIN
C  ISYMB    : 0 TRAIT - 1 SYMBOLE
C  IBOITE   : MAX ET MIN DES AXES IMPOSES PAR L'UTILISATEUR (IBOITE = 0)
C                    OU RECUPERER DANS BOITE  (IBOITE = 1)
C  BOITE(1) : MINIMUM EN X IMPOSEE PAR L'UTILISATEUR
C       (2)   MAXIMUN EN X -----------------------
C       (3)   MINIMUN EN Y -----------------------
C       (4)   MAXIMUN EN Y -----------------------
C  NFMAT     : ETIQUETTE DU FICHIER CONTENANT LA S.D.E MUA OU AMAT
C  IPAS      : 0 ACCES DE MANIERE INTERACTIF AU MENU
C                           GRAPHIQUE (ZOOM + - SOFCOPIE ...)
C                         <> 0 BATCH COMPLET
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : B. MULLER  INRIA 1987
C  ...................................................................
      CHARACTER*30 LEGX,LEGY,LEGCUR,LEGCU1(*)
      CHARACTER*4 OUINON,NOMT,CHAR4,TYPESD,IMPRES(11,2)*37,NUMALP*1
      CHARACTER*72 FICNOP,NOMNOP(10),FICB,NOMB(10),NOMCOO(10)
      INTEGER PILE,IPARI(10),IPARO(10)
      DIMENSION NOPTRA(8),NFB(10),NINOPO(10),NIB(10),IP2(20),NP2(20),
     +        NFCOOR(10),NICOOR(10),NP1(20),IP1(20)
      DIMENSION M(*),XM(*),BOITE(4)
      COMMON /TRAVA1/ NTITRE(20),IFIL(9),IMPRE,IMPLEC,INILEC,IFI
C     ******  COMMONS DE TRACE :
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDI23
C     MEMOIRE DE LA CHAINE 'STRING' POUR DEFDEV
      COMMON/COMTRC/STRING
      CHARACTER*72 STRING
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XMIO(10),XMAO(10),
     +                YMIO(10),YMAO(10),ZMIO(10),ZMAO(10)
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
C     ******  COMMONS PROPRES A TRAKOU   ******
      COMMON/ LEGEN2 /LEGX(10),LEGY(10),LEGCUR(20,10)
      COMMON/ TRGRAX /IDEFGR,IMODX,ITRACX,NBINTX,NBSUBX,XLONG,IFORMX,
     +                TAIXX,TAIXY,IQUAD
      COMMON/ TRGRAY /IMODY,ITRACY,NBINTY,NBSUBY,YLONG,IFORMY,
     +                TAIYX,TAIYY
C
  100 FORMAT(1X,78('&')/' MODULE BAPROF : ',20A4/1X,78('&'))
  110 FORMAT(1X,78('&')/' FIN DU MODULE BAPROF '/1X,78('&'))
  120 FORMAT(' LA S.D DE D''UNITE ',I6,' DE TYPE ',A4,' EST RESTAUREE')
  220 FORMAT(' LA S.D OF UNIT ',I6,' OF TYPE ',A4,' IS RESTORED')
  130 FORMAT(' TERMINAL                            : ',I6 )
  210 FORMAT(1X,78('&')/' END OF MODULE BAPROF '/1X,78('&'))
 6002 FORMAT(A)
C
      IMPRIM = IINFO('I')
      ILANG = IINFO('LANGUE')
C
C     ----------------------------------------------------------------
C     ------   INITIALISATION ( PREMIER PASSAGE )   ------------------
C     ----------------------------------------------------------------
      NBRESD = 1
      NUMNO  = 1
      NUMB   = 1
      NUMBER = 1
      NFICBE = 0
      CALL DEFGRA
      IFORMX = -1
      IFORMY = -1
      NOPTRA(3) = ILEGE
      IF (ILEGE .EQ. 1) THEN
        IF ( ILANG .EQ. 0 ) THEN
           LEGX(NUMBER) = 'COLONNE '
           LEGY(NUMBER) = 'LIGNE   '
        ELSE
           LEGX(NUMBER) = 'COLUMN '
           LEGY(NUMBER) = 'ROW    '
        END IF
      ENDIF
C     --- LECTURE DU FICHIER NFIC
C         ET  CALCUL DU MIN ET DU MAX
      CALL NIVLIB(M,'AMAT',NIVEAU,1)
      CALL SDLEC2(M,NFMAT,'XTAB',IATAB,LTAB,TYPESD,NTAB,NIVSD)
      IF ( IMPRE .GT. 0 ) THEN
         WRITE (IMPRIM,100) NTITRE
         IF ( ILANG .EQ. 1 ) THEN
            WRITE (IMPRIM,220) NFMAT,TYPESD
         ELSE
            WRITE (IMPRIM,120) NFMAT,TYPESD
         END IF
         WRITE (IMPRIM,130) ITERM1
      END IF
         IF ( TYPESD .EQ. 'MUA ' ) THEN
            ITYPE = 0
         ELSE IF ( TYPESD .EQ. 'AMAT' ) THEN
            ITYPE = 1
         ELSE
           IMPRES(11,1) = ' %% ERREUR BAPROF : TYPE DE S.D. :  '
           IMPRES(11,2) = ' %% ERROR BAPROF : BAD D.S. TYPE :  '
           WRITE (IMPRIM,6002) IMPRES(11,ILANG+1),TYPESD
           CLOSE (NFMAT)
           NOMNOP(NUMBER) = ' '
           NUMBER = NUMBER - 1
         END IF
         NINOPO(NUMBER) = NIVEAU
C        ---   LIRE LE FICHIER : REMPLIR M(IATA)   ---
         CALL PRMUAM(M,NFMAT,NIVEAU,ITYPE,NORMIN,NTDL,NTCOEF,IATA,NOMT)
C
         NBRCOU = 1
C
         WRITE ( OUINON , '(A3,I1)' ) 'PRX',NUMBER-1
         CALL READRE(2,OUINON,IAX,NTCOEF,M,NRET)
         WRITE ( OUINON , '(A3,I1)' ) 'PRY',NUMBER-1
         CALL READRE(2,OUINON,IAY,NTCOEF,M,NRET)
         IP1(1) = IAX
         IP2(1) = IAY
         NP2(1) = NTCOEF
         NP1(1)  = 1
         DO 21 J=1,NTCOEF
            XM( IAX + J - 1 ) =   FLOAT( M( IATA + 2 * ( J - 1 ) + 1 ) )
            XM( IAY + J - 1 ) = - FLOAT( M( IATA + 2 * ( J - 1 )     ) )
   21    CONTINUE
         CALL TUER(NOMT,M)
         XMIO(NUMBER) = 0.
         XMAO(NUMBER) = FLOAT( NTDL ) + 1
         YMIO(NUMBER) = - FLOAT( NTDL ) - 1.
         YMAO(NUMBER) = 0.
C
         IMODX = 2
         IMODY = 2
         IF ( NTDL .LE. 30 ) THEN
            XLONG = 6.
            YLONG = 6.
         ELSE IF ( NTDL .LE. 100 ) THEN
            XLONG = 10.
            YLONG = 10.
         ELSE
            XLONG = 30.
            YLONG = 30.
         END IF
C
      IF (IBOITE .EQ. 0) THEN
        XMIZ(1) = XMIO(1)
        XMAZ(1) = XMAO(1)
        YMIZ(1) = YMIO(1)
        YMAZ(1) = YMAO(1)
      ELSE
        XMIZ(1) = BOITE(1)
        XMAZ(1) = BOITE(2)
        YMIZ(1) = BOITE(3)
        YMAZ(1) = BOITE(4)
      ENDIF
        XMIZ(6) = XMIZ(1)
        XMAZ(6) = XMAZ(1)
        YMIZ(6) = YMIZ(1)
        YMAZ(6) = YMAZ(1)
C     ---   INITIALISATIONS DES COMMONS TRGRAX,TRGRAY
      IDEFGR = IDEFG1
      NOPTRA(1) = 1
      IF (IDEFGR.EQ.1) THEN
C
C      MODE MANUEL
C
C     ---   INITIALISATIONS DES LEGENDES
        NOPTRA(1) = ISYMB
        NOPTRA(2) = ITRAIT
        NOPTRA(4) = LEGCU
        IF (LEGCU .EQ. 1) LEGCUR(1,1) = LEGCU1(1)
        NOPTRA(5) = 0
      ENDIF
      NOPTRA(6) = 0
      IELEG  = 1
      IEZOOM = 0
      IEZOM1 = IEZOOM
      LUXE   = 0
      DO 2 I=1,10
         NOMNOP(I) = ' '
         NOMB(I)   = ' '
         NFB(I)    = 0
         PILE(I)   = 0
         MODSD(I)  = 0
    2 CONTINUE
C     ------   TYPE DU TERMINAL ET TAILLE   ------
      ITERM   = ITERM1
      DO 10 I = 1 , 6
        IPAR(I) = IPARO(I)
   10 CONTINUE
      DO 11 I = 1 , 4
        IPAR(6+I) = IPARI(I)
   11 CONTINUE
      STRING=' '
      CALL DEFDEV(ITERM,IPAR,IPAR(7),STRING)
      IETAI   = 1
      IF ( TAILLE .EQ. 0. ) IETAI = 0
C
    3 CONTINUE
      ILANG  = IINFO('LANGUE')
      IMPRIM = IINFO('I')
      IDEP   = 1
      IF (IPAS .EQ. 0) THEN
          IPAS= 1
      ELSE
        IPAS = -2
      ENDIF
C
      INTERV = 0
      CALL TRAKOU(M,M,M,IP1,IP2,NBRCOU,NP1,NP2,IPAS,INTERV)
      CALL ENDDEV(ABS(ITERM1))
      IF ( IMPRE .GT. 0) THEN
        IF ( ILANG .EQ. 1 ) THEN
           IF (IMPRE .GT. 0) WRITE (IMPRIM,210)
        ELSE
           IF (IMPRE .GT. 0) WRITE (IMPRIM,110)
        END IF
      ENDIF
      END
