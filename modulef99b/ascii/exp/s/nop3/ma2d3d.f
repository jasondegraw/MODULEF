      SUBROUTINE MA2D3D(M,NFNOP1,NINOPE,NFNOPS,NINOPS,IZSUP,
     +                 ZINF,ZSUP,NBSEC1,IDECV,IREF,NRINF,NRSUP,
     +                 NNREFV,NANOV,NNREFI,NANOI,NNREFS,NANOS,
     +                 ZINT,FONINT,XYZ23)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : MAILLAGE 3-D A PARTIR D'UN MAILLAGE 2-D
C  ---
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  M       : LE SUPER TABLEAU
C  NF(NI)NOPE(S) : FICHIER ET NIVEAU DE LA S.D.E. (S.) NOPO
C  IZSUP   : PARAMETRE DE MAILLAGE
C           0 : MONTEE VERTICALE
C           1 : COORDONNEES DE LA DERNIERE SECTION DONNEES PAR
C               LE SOUS-PROGRAMME XYZ23(ISEC,NUM,NREF,X2,Y2,X3,Y3,Z3)
C           2 : COORDONNEES DE CHAQUE SECTION DONNEES PAR XYZ23
C  ZINF    : COTE INFERIEURE DU MAILLAGE   ( SI IZSUP < 2 )
C  ZSUP    : COTE DE LA FACE SUPERIEURE    ( SI IZSUP = 0 )
C  NBSEC   : NOMBRE DE SECTIONS
C  IDECV   : CODE DE DECOUPE DES ARETES VERTICALES ( NBSEC>2  IZSUP<2)
C           0 : POINTS EQUIDISTANTS
C           1 : DONNEZ PAR LE TABLEAU ZINT(1:NBSEC)
C  IREF    : PARAMETRE DE TRANSMISSION DES NUMEROS DE REFERENCE
C  NRINF   : NUMERO DE REFERENCE DE LA FACE INFERIEURE
C  NRSUP   : NUMERO DE REFERENCE DE LA FACE SUPERIEURE
C  NNREFV  : NOMBRE DE NUMEROS DE REFERENCE DU MAILLAGE 2-D TRANSMIS
C            AUX ARETES OU FACES VERTICALES
C  NANOV   : TABLEAU DE CORRESPONDANCE ANCIEN-NOUVEAU
C  NNREFI  : NOMBRE DE NUMEROS DE REFERENCE DU MAILLAGE 2-D TRANSMIS
C            A LA FACE INFERIEURE
C  NANOI   : TABLEAU DE CORRESPONDANCE ANCIEN-NOUVEAU
C  NNREFS  : NOMBRE DE NUMEROS DE REFERENCE DU MAILLAGE 2-D TRANSMIS
C            A LA FACE SUPERIEURE
C  NANOS   : TABLEAU DE CORRESPONDANCE ANCIEN-NOUVEAU
C  ZINT    : TABLEAU DES COORDONNEES INTERMEDIAIRES  ( DE 1 A NBSEC )
C  FONINT  : .FALSE.  VALEUR HISTORIQUE FORCEE , NE SERT A RIEN !
C  XYZ23   : NOM DE LA FONCTION A FOURNIR POUR L'INTERPOLATION DES
C            SECTIONS INTERMEDIAIRES
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  :  F.PISTRE   INRIA  FEVRIER   1982
C                  A.GOLGOLAB INRIA  SEPTEMBRE 1988
C  ..................................................................
      PARAMETER ( MAXDEF = 100 )
      COMMON /TRAVA1/ NTITRE(20),IFILL1(9),IMPRE,IFILL(3)
      CHARACTER*80 KINFO,K
      LOGICAL FONINT,BFONC
      EXTERNAL XYZ23
      INTEGER M(*),NZNOPO(19),NANOV(2,*),NANOI(2,*),NANOS(2,*)
      REAL    XINT,ZINT(0:*)
      INTEGER IINT,DESREF(5,MAXDEF)
      REAL    MATR(4,4)
      INTEGER NUCOUC(3)
      EQUIVALENCE ( IINT,XINT )
C
  100 FORMAT(/' %% WARNING MA2D3D : VERSION 1989 , CE MODULE SERA ',
     +       ' MODIFIE EN 1990 '/
     +       '            LE NOUVEAU S''APPELLE MA2D3E EN 1989 '/
     +       '            IL S''APPELLERA DE NOUVEAU MA2D3D EN 1990 '/)
  200 FORMAT (1X,78('&')/' MODULE MA2D3D : ',20A4/1X,78('&'))
  210 FORMAT (1X,78('&')/' FIN DU MODULE MA2D3D '/1X,78('&'))
C
      IMPRIM = IINFO('IMPRIMANTE')
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,200) NTITRE
      WRITE (IMPRIM,100)
C
C      === LA FONCTION DE MONTEE ======================================
C
      CALL MATUNI(MATR)
      BFONC = .FALSE.
      NBSEC = NBSEC1 - 1
      NBFON = 1
      NUCOUC(1) = 0
      NUCOUC(2) = NBSEC
      IF ( IDECV .EQ. 1 ) THEN
          LZINT = NBSEC1
          CALL READRE(2,'ZIN1',IAZINT,LZINT,M,NRET)
          XINT = ZINF
          M( IAZINT ) = IINT
          XINT = ZSUP
          M( IAZINT + NBSEC1 - 1 ) = IINT
          DO 10 I=1,NBSEC1-2
             XINT = ZINT(I-1)
             M( IAZINT + I ) = IINT
   10     CONTINUE
      END IF
      IF ( IZSUP .EQ. 0 ) THEN
         IF ( IDECV .EQ. 0 ) THEN
            NUCOUC(3) = -1
            VX = 0
            VY = 0
            VZ = (ZSUP - ZINF) / FLOAT(NBSEC)
            CALL TRSLL(VX,VY,VZ,MATR(1,1))
         ELSE
            NUCOUC(3) = -4
         ENDIF
C
      ELSE IF ( IZSUP .EQ. 1 ) THEN
         IF ( IDECV .EQ. 0 ) THEN
            NUCOUC(3) = -5
         ELSE
            NUCOUC(3) = -6
         ENDIF
C
      ELSE IF ( IZSUP .EQ. 2 ) THEN
         NUCOUC(3)  = -3
         BFONC = .TRUE.
      ENDIF
C
C      === REFERENCES ==================================================
C
      NBDES = 0
      IF ( NRINF .NE. 0 ) THEN
C        ===   FACE INF :
         NBDES = NBDES + 1
         DESREF(1,NBDES) = 0
         DESREF(2,NBDES) = 0
         DESREF(3,NBDES) = 0
         DESREF(4,NBDES) = -1
         DESREF(5,NBDES) = NRINF
      ENDIF
C
      IF ( NRSUP .NE. 0 ) THEN
C        ===   FACE SUP :
         NBDES = NBDES + 1
         DESREF(1,NBDES) = NBSEC
         DESREF(2,NBDES) = NBSEC
         DESREF(3,NBDES) = 0
         DESREF(4,NBDES) = -1
         DESREF(5,NBDES) = NRSUP
      ENDIF
C
C
      DO 1 I = 1 , NNREFV
C        ===   POINT -> ARETE :
         NBDES = NBDES + 1
         DESREF(1,NBDES) = 0
         DESREF(2,NBDES) = NBSEC
         DESREF(3,NBDES) = 6
         DESREF(4,NBDES) = NANOV(1,I)
         DESREF(5,NBDES) = NANOV(2,I)
C        ===   ARETE -> FACE :
         NBDES = NBDES + 1
         DESREF(1,NBDES) = 0
         DESREF(2,NBDES) = NBSEC
         DESREF(3,NBDES) = 3
         DESREF(4,NBDES) = NANOV(1,I)
         DESREF(5,NBDES) = NANOV(2,I)
    1 CONTINUE
C
      IF ( IREF .EQ. 2 ) THEN
         DO 2 I = 1 , NNREFI
C           ===   FACE INF :
            NBDES = NBDES + 1
            DESREF(1,NBDES) = 0
            DESREF(2,NBDES) = 0
            DESREF(3,NBDES) = 4
            DESREF(4,NBDES) = NANOI(1,I)
            DESREF(5,NBDES) = NANOI(2,I)
C
            NBDES = NBDES + 1
            DESREF(1,NBDES) = 0
            DESREF(2,NBDES) = 0
            DESREF(3,NBDES) = 7
            DESREF(4,NBDES) = NANOI(1,I)
            DESREF(5,NBDES) = NANOI(2,I)
    2    CONTINUE
C
         DO 3 I = 1 , NNREFS
C           ===   FACE SUP :
            NBDES = NBDES + 1
            DESREF(1,NBDES) = NBSEC
            DESREF(2,NBDES) = NBSEC
            DESREF(3,NBDES) = 4
            DESREF(4,NBDES) = NANOS(1,I)
            DESREF(5,NBDES) = NANOS(2,I)
C
            NBDES = NBDES + 1
            DESREF(1,NBDES) = NBSEC
            DESREF(2,NBDES) = NBSEC
            DESREF(3,NBDES) = 7
            DESREF(4,NBDES) = NANOS(1,I)
            DESREF(5,NBDES) = NANOS(2,I)
    3    CONTINUE
      ENDIF
C
      EPS = 0.001
      CALL MA2D3E(M,M,NFNOP1,NINOPE,NFNOPS,NINOPS,NBSEC,EPS,
     +            NBFON,NUCOUC,MATR,.FALSE.,.TRUE.,
     +            DESREF,NBDES,M(IAZINT),BFONC,XYZ23,XYZ23)
      CALL TUER('ZIN1',M)
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,210)
      END
