      SUBROUTINE MA23MA(M,XM,NOP42,NOP52,NOP43,NOP53,NBCOU,NELEM,NE2D,
     +           NNOE2D,LPGDN3,LNOP4S,LNOP5S,EPS,NBFONC,NUCOU,MAT,
     +           COLLER,RAPIDE,DESREF,NBDES,ZINT,MXREF,MXSD,BFONC,
     +           ITABRF,XYZ23,XYZ33,NDIM2)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : MAILLEUR TRIDIMENSIONNEL PAR COUCHES :
C ---   VERSION 1989 ...
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C ENTREE :
C     M,XM   : LE SUPER TABLEAU
C     NOP42  : TABLEAU NOP4 2D
C     NOP52  : TABLEAU NOP5 2D
C     NBCOU  : NOMBRE DE COUCHES
C     NE2D   : NOMBRE D'ELEMENTS DU MAILLAGE 2D
C     NNOE2D : NOMBRE DE NOEUDS DU MAILLAGE 2D
C     COLLER : = .TRUE. --> ON COLLE LA DERNIERE COUCHE A LA PREMIERE
C     RAPIDE : = .TRUE. --> ALGORITHME RAPIDE: PAS DE VERIF DE VOLUME
C                SINON VERIFICATION DE VOLUME DES ELEMENTS GENERES
C     DESREF: DESCRIPTION DES TRANSFERTS DE REFERENCE (VOIR REFCOW)
C     NBDES : NOMBRE DE DESCRIPTIONS DIFFERENTES
C     ZINT(0) : COTE DE LA BASE INFERIEURE
C     ZINT(*) : TABLEAU DES ADRESSAGE MANUELS DE Z
C     BFONC = .TRUE. SI  DE LA BASE INF DONNEE PAR FONCTION
C     ITABRF : TABLEAU DES REFERENCES DES POINTS
C     XYZ23 : FONCTION
C     NDIM2 : DIMENSION DU NOPO 2D
C SORTIE :
C     NOP43  : NOUVEAU TABLEAU NOP4  3D
C     NOP53  : NOUVEAU TABLEAU NOP5  3D
C     NPOI3  : NOMBRE D'ELEMENTS REDUITS A UN POINT APRES LE MAILLAGE
C     NELEM(1:8) : NPOI3  : NBRE DE POINTS     NSEG3  : NBRE DE SEGMENTS
C            NTRI3  : NBRE DE TRIANGLES  NQUA3  : NBRE DE QUADRANGLES
C            NTET3  : NBRE DE TETRAEDRES NPEN3  : NBRE DE PENTAEDRES
C            NHEX3  : NBRE D'HEXAEDRES   NSUP3  : NBRE DE SUPER ELEMENTS
C     LPGDN3 : PLUS GRANDE DIFFERENCE ENTRE LES NUMEROS DE 2 NOEUDS ...
C     LNOP4S : LONGUEUR REELLE DU TABLEAU NOP4
C     LNOP5S : LONGUEUR REELLE DU TABLEAU NOP5
C     MXREF  : MAX DES NUMEROS DE REFERENCE
C     MXSD   : MAX DES NUMEROS DE SOUS-DOMAINES
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR :  A.GOLGOLAB  INRIA  1988
C ......................................................................
      INTEGER M(*),NOP52(*),NOP53(*),DESREF(*),ITABRF(*)
      INTEGER NUCOU(3,*),NELEM(8)
      REAL    XM(*),NOP42(NDIM2,*),NOP43(3,*)
      REAL    MAT(4,4,*),BID(3),ZINT(0:NBCOU)
      LOGICAL COLLER,RAPIDE,BFONC
      EXTERNAL XYZ23,XYZ33
C
      IMPRIM = IINFO('I')
C
C      === INITIALISATION ===
C      ---    ADRESSSAGE DES TABLEAUX DE POINTEURS   ---
      CALL READRE(1,'PNEL',IAPNEL,NE2D,M,NRET)
      CALL READRE(1,'PNPO',IAPNPO,NNOE2D,M,NRET)
      CALL READRE(1,'PNPN',IAPNPN,NNOE2D,M,NRET)
      IF ( .NOT. RAPIDE ) THEN
         CALL READRE(2,'VIRT',IAVIRT,3*NNOE2D,M,NRET)
      ELSE
         IAVIRT = 1
      ENDIF
C
      IF ( .NOT. BFONC ) THEN
         DO 1 I = 1 , NNOE2D
            NOP43(1,I) = NOP42(1,I)
            NOP43(2,I) = NOP42(2,I)
            IF ( NDIM2 .EQ. 2 ) THEN
               NOP43(3,I) = ZINT(0)
            ELSE
               NOP43(3,I) = NOP42(3,I)
            ENDIF
            M(IAPNPO+I-1) = I
    1    CONTINUE
      ELSE
         N = 0
C         BIDREF = 0
         DO 2 I = 1  , NNOE2D
            BID(1) = NOP42(1,I)
            BID(2) = NOP42(2,I)
            IF ( NDIM2 .EQ. 2 ) THEN
               BID(3) = ZINT(0)
            ELSE
               BID(3) = NOP42(3,I)
            ENDIF
            CALL MA23FO(M,N,I,ITABRF(I),NOP42(1,I),BID,NOP43(1,I),
     +                  ZINT,NBFONC,NUCOU,MAT,XYZ23,XYZ33)
            M(IAPNPO+I-1) = I
    2    CONTINUE
      ENDIF
C
      IF ( .NOT. RAPIDE ) THEN
         DO 3 I = 1 , NNOE2D
            XM(IAVIRT+3*(I-1)  ) =  NOP43(1,I)
            XM(IAVIRT+3*(I-1)+1) =  NOP43(2,I)
            XM(IAVIRT+3*(I-1)+2) =  NOP43(3,I)
    3    CONTINUE
      ENDIF
C
      NP3   = NNOE2D
      DO 4 I=1,8
         NELEM(I) = 0
    4 CONTINUE
      LPGDN3 = 0
C      NE3D   = 0     OPTIM
      LNOP5S = 0
      MXREF  = 0
      MXSD   = 0
C      ---   TABLEAU DE POINTEURS DANS NOP5   ---
      M(IAPNEL) = 1
      DO 5 I = 1 , NE2D-1
         M(IAPNEL+I) = ISNOP5(NOP52,M(IAPNEL+I-1),1)
    5 CONTINUE
C
C      ===   MAILLAGE ELEMENT PAR ELEMENT   ===
C
      DO 9 I = 1 , NBCOU
         IF ( COLLER .AND. I .EQ. NBCOU ) THEN
            DO 6 K = 1 , NNOE2D
               M(IAPNPN+K-1) = K
    6       CONTINUE
         ELSE
            DO 7 K = 0 , NNOE2D-1
               M(IAPNPN+K) = 0
    7       CONTINUE
         ENDIF
         DO 8 J = 1 , NE2D
            CALL MA23EL(M,NOP52(M(IAPNEL+J-1)),I,NOP42,NOP43,
     +                  NOP53(LNOP5S+1),LNOP5E,M(IAPNPO),M(IAPNPN),
     +                  NCGEEL,LPGDN,NP3,EPS,NBFONC,NUCOU,MAT,
     +                  RAPIDE,M(IAVIRT),DESREF,NBDES,ZINT,MXR,ITABRF,
     +                  XYZ23,XYZ33,NDIM2)
C
            IF ( NCGEEL .EQ. 0 ) GO TO 8
            MXSD   = MAX( MXSD   , NOP53(LNOP5S+3) )
            LPGDN3 = MAX( LPGDN3 , LPGDN )
            LNOP5S = LNOP5S + LNOP5E
C            NE3D   = NE3D+1
            LPGDN3 = MAX( LPGDN3 , LPGDN )
            MXREF  = MAX( MXR    , MXREF )
            IF ( NCGEEL .EQ. 1 ) THEN
                NELEM(1) = NELEM(1) + 1
            ELSE IF ( NCGEEL .EQ. 2 ) THEN
                NELEM(2) = NELEM(2) + 1
            ELSE IF ( NCGEEL .EQ. 3 ) THEN
                NELEM(3) = NELEM(3) + 1
            ELSE IF ( NCGEEL .EQ. 4 ) THEN
                NELEM(4) = NELEM(4) + 1
            ELSE IF ( NCGEEL .EQ. 5 ) THEN
                NELEM(5) = NELEM(5) + 1
            ELSE IF ( NCGEEL .EQ. 6 ) THEN
                NELEM(6) = NELEM(6) + 1
            ELSE IF ( NCGEEL .EQ. 7 ) THEN
                NELEM(7) = NELEM(7) + 1
            ELSE IF ( NCGEEL .EQ. 8 ) THEN
                NELEM(8) = NELEM(8) + 1
            ELSE
                WRITE (IMPRIM,100) NCGEEL
                CALL TILT
            END IF
    8    CONTINUE
         CALL TRTATA(M(IAPNPN),M(IAPNPO),NNOE2D)
    9 CONTINUE
C
      LNOP4S = NP3 * 3   
C
C 100 FORMAT(' %% ERROR MA23MA : NCGE = ',I6,' IMPOSSIBLE ')            #GB
C
  100 FORMAT(' %% ERREUR MA23MA : NCGE = ',I6,' IMPOSSIBLE ')           #F
C
      END
