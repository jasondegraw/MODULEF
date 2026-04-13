      SUBROUTINE BACOUR(M,XM,IOPTX,IOPTY,FACTX,FACTY,ILEGE,LEGXX,LEGYY,
     +            LEGCU,LEGCU1,ISYMB,IBOITE,BOITE,ITERM1,ITERM2,TAILLE,
     +            ITRAIT,NFIC,INTERV)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : TRACE DES COURBES DONNEES , DANS UN FICHIER ,PAR X(*),Y(*)
C  ---     EVIDEMMENT LES POSSIBILITES DU MODULE SONT FAIBLES EN REGARD
C          DE CELLES OFFERTES PAR TRAKOU
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  -------------------
C  M,XM   : LE SUPER TABLEAU
C  ITERM1,ITERM2 : LES PARAMETRES DEFINISSANT LE TERMINAL
C  TAILLE    : TAILLE DU DESSIN EN CM. OU 0. ( AUTO )
C  IOPTX(1:6)  : PERMET DE DEFINIR L'AXE DES X ( ECHELLE , GRADUATIONS )
C               (CF RAPPORT MODULEF 96 CHAPITRE 5)
C          (1) 0 MODE AUTOMATIQUE , 1 REMPLIR IOPTX,IOPTY,FACTX,FACTY
C          (2) MODE DE GRADUATION
C          (3) TYPE DE TRACE
C          (4) NOMBRE D'INTERVALLES
C          (5) NOMBRE DE SUBDIVISONS DE CHAQUE INTERVALLE
C          (6) FORMAT DES VALEURS SUR L'AXE
C  FACTX(1:3)  :
C          (1) LONGEUR DES INTERVALLES
C          (2) FACTEUR DE TAILLE DES CARACTERES EN X ( ENTRE 0. ET 1. )
C          (3) FACTEUR DE TAILLE DES CARACTERES EN Y
C  IOPTY(1:5)  : LA SIGNIFICATION DE IOPTY(1:5) = IOPTX(2:6) POUR
C                 L'AXE DES Y
C  FACTY(1:3) : IDEM QUE FACTX POUR L'AXE Y
C  ILEGE    : LEGENDE AXES (1 : OUI , 0 : NON , PAS DE VALEURS )
C  LEGX,LEGY: LEGENDE DES AXES EN X ET Y SI ILEGE = 1
C  LEGCU    : LEGENDE DES COURBES (1 : OUI , 0 : NON)
C  LEGCU1   : LEGENDE DES COURBES SI ILEGC = 1
C  ITRAIT   : EPAISSEUR DU TRAIT
C  TAILLE   : TAILLE DU DESSIN
C  ISYMB    : TRACE DES COURBES PAR : 0 TRAIT , - 1 SYMBOLE
C  IBOITE   : MAX ET MIN DES AXES AUTOMATIQUES ( IBOITE = 0)
C                    OU RECUPERES DANS BOITE   ( IBOITE = 1)
C  BOITE(1) : MINIMUM EN X IMPOSE PAR L'UTILISATEUR
C       (2)   MAXIMUN EN X -----------------------
C       (3)   MINIMUN EN Y -----------------------
C       (4)   MAXIMUN EN Y -----------------------
C  NFIC     : ETIQUETTE DU FICHIER
C  INTERV   : = 0 LA COURBE EST TRACEE EN CONTINU
C             > 0 ON LEVE LA PLUME TOUS LES INTERV INTERVALLES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : B. MULLER  INRIA 1987
C  ...................................................................
      CHARACTER*30 LEGX,LEGY,LEGCUR,LEGXX(*),LEGYY(*),LEGCU1(*)
      CHARACTER*72 FICNOP,NOMNOP(10),FICB,NOMB(10),NOMCOO(10)
      INTEGER PILE
      DIMENSION NOPTRA(8),NFB(10),NINOPO(10),NIB(10),IP2(20),NP2(20),
     +        NFCOOR(10),NICOOR(10),IOPTXX(9),IOPTYY(8),NP1(20),IP1(20)
     +        ,FACTX(3),FACTY(3)
      DIMENSION M(*),XM(*),IOPTX(*),IOPTY(*),BOITE(4)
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
      EQUIVALENCE (IOPTXX(1),IDEFGR),(IOPTYY(1),IMODY)
C
  100 FORMAT(1X,78('&')/' MODULE BACOUR : ',20A4/1X,78('&'))
  110 FORMAT(1X,78('&')/' FIN DU MODULE BACOUR '/1X,78('&'))
  120 FORMAT(' FICHIER FORMATTE  : ',I6,I6 )
  220 FORMAT(' FORMATTED FILE    : ',I6,I6 )
  130 FORMAT(' TERMINAL                            : ',I6,I6 )
  210 FORMAT(1X,78('&')/' END OF MODULE BACOUR '/1X,78('&'))
C
      IMPRIM = IINFO('I')
      ILANG = IINFO('LANGUE')
      IF ( IMPRE .GT. 0 ) THEN
         WRITE (IMPRIM,100) NTITRE
         IF ( ILANG .EQ. 1 ) THEN
            WRITE (IMPRIM,220) NFIC
         ELSE
            WRITE (IMPRIM,120) NFIC
         END IF
         WRITE (IMPRIM,130) ITERM1,ITERM2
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
C     --- LECTURE DU FICHIER NFIC
C         ET  CALCUL DU MIN ET DU MAX
      REWIND(NFIC)
      READ(NFIC,*) NBKOUP
      CALL MAXTAM(M,IADRE,LONG)
      CALL READRE(1,':BCO',IADRE,LONG,M,NRET)
      IADRES = IADRE
      LONG1 = 0
      DO 30 K = 1 , NBKOUP
        READ(NFIC,*) NP2(K) ,(XM(IADRES + I-1) ,I=1,NP2(K))
        NP1(K) = 1
        IP1(K) = IADRES
        IP2(K) = IADRES + NP2(K)
        READ(NFIC,*) (XM(IP2(K) + I -1) ,I= 1, NP2(K))
        IADRES = IP2(K) + NP2(K)
        LONG1 = LONG1 + 2*NP2(K)
        CALL MINMAX(NP2(K),XM(IP1(K)),1,1,1,1,VALMIX,VALMAX)
        CALL MINMAX(NP2(K),XM(IP2(K)),1,1,1,1,VALMIY,VALMAY)
        IF ( K.EQ. 1 ) THEN
           XMIO(1) = VALMIX
           XMAO(1) = VALMAX
           YMIO(1) = VALMIY
           YMAO(1) = VALMAY
        ELSE
           XMIO(1) = MIN( VALMIX,XMIO(1) )
           XMAO(1) = MAX( VALMAX,XMAO(1) )
           YMIO(1) = MIN( VALMIY,YMIO(1) )
           YMAO(1) = MAX( VALMAY,YMAO(1) )
        END IF
   30 CONTINUE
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
      CALL READRE(1,':BCO',IADRE,LONG1,M,NRET)
      CALL DEFGRA
C     ---   INITIALISATIONS DES COMMONS TRGRAX,TRGRAY
      IDEFGR = IOPTX(1)
      IF (IDEFGR.EQ.1) THEN
C
C      MODE MANUEL
C
        XLONG1 = XLONG
        YLONG1 = YLONG
        DO 10 I = 1 ,4
          IOPTXX(I+1) = IOPTX(I+1)
          IOPTYY(I) = IOPTY(I)
   10   CONTINUE
          IOPTXX(7) = IOPTX(6)
          IOPTYY(6) = IOPTY(5)
          XLONG     = FACTX(1)
          YLONG     = FACTY(1)
          TAIXX     = FACTX(2)
          TAIXY     = FACTX(3)
          TAIYX     = FACTY(2)
          TAIYY     = FACTY(2)
        IF (IMODX .EQ. 0) XLONG = XLONG1
        IF (IMODY .EQ. 0) YLONG = YLONG1
      ENDIF
C     ---   INITIALISATIONS DES LEGENDES
      NOPTRA(1) = ISYMB
      NOPTRA(2) = ITRAIT
      NOPTRA(3) = ILEGE
      IF (ILEGE .EQ. 1) THEN
        DO 20 I = 1 , NBKOUP
         LEGX(I) = LEGXX(I)
         LEGY(I) = LEGYY(I)
   20   CONTINUE
      ENDIF
      NOPTRA(4) = LEGCU
        IF (LEGCU .EQ. 1)  THEN
          DO 50 I = 1 , NBKOUP
            LEGCUR(I,1) = LEGCU1(I)
   50   CONTINUE
      ENDIF
      NOPTRA(5) = 0
      IF (IMODX .LT. 0) NOPTRA(5) = 1
      IF (IMODY .LT. 0) THEN
        IF (NOPTRA(5) .EQ. 1) THEN
          NOPTRA(5) = 3
        ELSE
          NOPTRA(5) = 2
        ENDIF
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
      CALL TRAKOU(M,M,M,IP1,IP2,NBKOUP,NP1,NP2,IPAS,INTERV)
      IF ( IMPRE .GT. 0) THEN
        IF ( ILANG .EQ. 1 ) THEN
           IF (IMPRE .GT. 0) WRITE (IMPRIM,210)
        ELSE
           IF (IMPRE .GT. 0) WRITE (IMPRIM,110)
        END IF
      ENDIF
      END
