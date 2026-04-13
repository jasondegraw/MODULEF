      SUBROUTINE BAVITE(M,XM,DM,NFMAIL,NIMAIE,NFCOOE,NICOOE,NFBE,NIBE
     +     ,FLECH1,IFLEC1,VMI1,CHRINK,NCAS,NTAB,ITERM1,IPARO,IPARI,
     +        TAILLE,IOPTRA,IPAS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : - TRACE UN MAILLAGE 2D ( S.D. MAIL - COOR  ) EN !!!! BATCH !!
C  ---     EVIDEMMENT LES POSSIBILITES DU MODULE SONT FAIBLES EN REGARD
C          DE CELLES OFFERTES PAR TRMACO.
C          - VISUALISATION DES VITESSES .
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  -------------------
C  M,XM,DM   : LE SUPER TABLEAU
C  NF(NI)MAIL: LA S.D.E.MAIL
C  NF(NI)COOR: LA S.D.E.COOR
C  NF(NI)BE  : LA S.D.E. B      ( SI IOPTRA(2) =/ 0 )
C  RAPOR     : SI IOPTRA(2) =/ 0  RAPPORT D'AMPLIFICATION
C  CHRINK    : RAPPORT DE SHRINK SI IOPTRA(1 OU 2 ) = 4
C  NTAB      : NUMERO DU TABLEAU B4 A TRAITER
C  NCAS      : CAS DE CHARGE DE LA S.D.E. B A VISUALISER
C  FLECH1    : LONGUEUR MAXIMUN D'UNE FLECHE
C  IFLEC1    : TYPE DE L'EXTREMITE DE LA FLECHE
C              1 NORMALISEE OUVERTE
C             -1 ---------- FERMEE
C              2 FIXE OUVERTE
C             -2 FIXE FERMEE
C  VMI1      : VALEUR DE L'EXTRIMITE DE LA FLECHE LORSQUE ABS(IFLEC) =2
C  ITERM1,ITERM2 : LES PARAMETRES DEFINISSANT LE TERMINAL
C  TAILLE    : TAILLE DU DESSIN EN CM. OU 0. ( AUTO )
C  IOPTRA(6) : OPTION DE TRACE :
C       ------   CAS 2D ------
C       IOPTRA(1) = 0 ( RIEN ) , 1 ( MAILLAGE )  , 2 ( CONTOUR )
C                   3 ( FRONTIERES REFERENCEES ) , 4 ( SHRINK )
C       IOPTRA(2) = 0 MAILLAGE SEUL  : 1 MAILLAGE + VITESSE
C       IOPTRA(3) = 0 ( PAS DE NUMERO ) , 1 ( ELEMENTS ) , 2 ( POINTS )
C                   3 ( NOEUDS )        , 4 ( SOUS-DOMAINES ) ,
C                   5 ( REF. TOUS ), 6 ( REF. POINTS ), 7 ( REF. NOEUDS)
C                   8 ( REF. ARETES )
C       IOPTRA(4) = 0 TOUS LES NUMEROS , N LE NUMERO N SEULEMENT
C       IOPTRA(5) = 0,1,2... TYPE DE TRAITS POUR LE MAILLAGE
C       IOPTRA(6) = IDEM A IOPTRA(5) POUR LA VITESSE
C       IPAS      : 0 ACCES DE MANIERE INTERACTIF AU MENU
C                           GRAPHIQUE (ZOOM + - SOFCOPIE ...)
C                         <> 0 BATCH COMPLET
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : B. MULLER  INRIA 1987
C  ...................................................................
      CHARACTER*72 FICMAI,NOMMAI(10),FICB,NOMB(10),NOMCOO(10),
     +             FICCOO
      INTEGER PILE,SPECTR
      DIMENSION NOPTRA(7),NZMAIL(67),NZB(16),IOPTRA(6),VALEUR(200),
     +          NFB(10),NIMAIL(10),NIB(10),NFCOOR(10),NICOOR(10),
     +          IPARI(*),IPARO(*)
      DIMENSION M(*),XM(*),NOPTR(8),INDIC(200),VALIMP(10),COLIMP(0:10)
      DOUBLE PRECISION DM(*)
      COMMON/TRAVA1/NTITRE(20),IFIL1(9),IMPRE,IFIL(3)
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
      COMMON/ CTRQNO /NUMNO,NUMB,NIMAIL,NFCOOR,NICOOR,NFB,NIB,NOPTR,
     +                NFICBE
      COMMON/ CTRQSD /NOMMAI,NOMB,NOMCOO
      COMMON/ COMTRG /IOPTVU(10,5),OBS(10,5,3),PVU(10,5,3),
     +                ALPHA(10,5),BETA(10,5),ANGVI(10,5),ANGEL(10,5),
     +                IVERTI(10,5),DMIN(10,5),DMAX(10,5)
      COMMON/ COMTGZ /IEZOM1,CUBE(2,3),PVUNEW(3),ALFNEW,BETNEW
      COMMON/ COMCHA /IELEM,LINDIC,IEQUI,NEQUI,NDSMT,NDT,NTAB4,IFLEC,
     +                VALMIN,VALMAX,SHRINK,RAPORT,FLECHE,VMIN,VMAX
C     ******  TYPE ET VALEUR DES COUPES
  100 FORMAT(1X,78('&')/' MODULE BAVITE : ',20A4/1X,78('&'))
  110 FORMAT(1X,78('&')/' FIN DU MODULE BAVITE '/1X,78('&'))
  120 FORMAT(' FICHIER ET NIVEAU DE LA S.D.E. MAIL : ',I6,I6 /
     +       ' FICHIER ET NIVEAU DE LA S.D.E. COOR : ',I6,I6 )
  220 FORMAT(' FILE AND LEVEL OF THE I.D.S.   MAIL : ',I6,I6 /
     +       ' FILE AND LEVEL OF THE I.D.S.   COOR : ',I6,I6 )
  140 FORMAT(' FICHIER ET NIVEAU DE LA S.D.E. B    : ',I6,I6 )
  240 FORMAT(' FILE AND LEVEL OF THE I.D.S.   B    : ',I6,I6 )
  130 FORMAT(' TERMINAL                            : ',I6 )
  160 FORMAT(' %% ERREUR BAVITE : LA DIMENSION NDIM = ',I6,' N''EST PAS'
     +         ,' TRAITE !')
  210 FORMAT(1X,78('&')/' END OF MODULE BAVITE '/1X,78('&'))
C
C     ----------------------------------------------------------------
C     ------   INITIALISATION ( PREMIER PASSAGE )   ------------------
C     ----------------------------------------------------------------
      IMPRIM = IINFO('I')
      ILANG = IINFO('LANGUE')
      IF ( IMPRE .GT. 0 ) THEN
         WRITE (IMPRIM,100) NTITRE
         IF ( ILANG .EQ. 1 ) THEN
            WRITE (IMPRIM,220) NFMAIL,NIMAIE,NFCOOE,NICOOE
         ELSE
            WRITE (IMPRIM,120) NFMAIL,NIMAIE,NFCOOE,NICOOE
         END IF
         IF ( IOPTRA(2) .NE. 0 ) THEN
            IF ( ILANG .EQ. 1 ) THEN
               WRITE (IMPRIM,240) NFBE,NIBE
            ELSE
               WRITE (IMPRIM,140) NFBE,NIBE
            END IF
         END IF
         WRITE (IMPRIM,130) ITERM1
      END IF
      CALL SDREST(M,'MAIL',NFMAIL,NIMAIE,NZMAIL,67,NCMAIL,ICMAIL)
      IAN2 = M( ICMAIL + 8 )
      NDIM   = M( IAN2 )
      IF ( NDIM .NE. 2 ) THEN
         WRITE(IMPRIM,160)
         STOP
      ENDIF
      NBRESD = 1
      NUMNO  = 1
      NUMB   = 1
      NUMBER = 1
      NFICBE = 0
C     ---   INITIALISATIONS AUTOMATIQUES :
      DO 1 I=1,6
         NOPTRA(I) = IOPTRA(I)
    1 CONTINUE
      NOPTRA(2) = 3
      IF (IOPTRA(2) .EQ. 0) NOPTRA(2) = 0
      FLECHE = FLECH1
      IFLEC = IFLEC1
      VMIN = VMI1
      IELEG  = 1
      IEZOOM = 0
      IEZOM1 = IEZOOM
      SHRINK = CHRINK
      LUXE   = 0
      DO 2 I=1,10
         NOMMAI(I) = ' '
         NOMB(I)   = ' '
         NFB(I)    = 0
         PILE(I)   = 0
         MODSD(I)  = 0
    2 CONTINUE
      NTAB4 = NTAB
      NDSMT = NCAS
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
      IDEP   = 1
      IF (IPAS .EQ. 0) THEN
            IPAS= 1
        ELSE
          IPAS = -2
        ENDIF
C
      WRITE ( FICMAI, '(A19,I3)' ) 'S.D. MAIL DE NIVEAU',NIMAIE
      NOMMAI(NUMNO) = FICMAI
      NIMAIL(NUMNO) = NIMAIE
      WRITE ( FICCOO, '(A19,I3)' ) 'S.D. COOR DE NIVEAU',NICOOE
      NOMCOO(NUMNO) = FICCOO
      NICOOR(NUMNO) = NICOOE
      IF ( NOPTRA(2) .NE. 0 ) THEN
         WRITE ( FICB, '(A19,I3)' )   'S.D. B    DE NIVEAU',NIBE
         NOMB(NUMB) = FICB
         NIB(NUMB)  = NIBE
      END IF
C
      NFB(1) = NFBE
      NFMAIL = 0
      NFCOOR(1) = NFCOOE
      SPECTR =1
      CALL TRMACO(M,XM,DM,IPAS,NFMAIL,NIMAIL,NFCOOR,NICOOR,
     +                  NFB,NIB,NOPTRA,VALEUR,INDIC,SPECTR,
     +            VALIMP,COLIMP)
      CALL ENDDEV(ABS(ITERM1))
      IF (IMPRE .GT. 0) THEN
        IF (ILANG .EQ. 0) THEN
          WRITE(IMPRIM,110)
        ELSE
         WRITE(IMPRIM,210)
        ENDIF
      ENDIF
      END
