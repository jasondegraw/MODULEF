      SUBROUTINE MA23EL(M,NOP52,ICOU,NOP42,NOP43,NOP53,LNOP5E,IPNPO,
     +                  IPNPN,NCGEEL,LPGDN,NP3,EPS,NBFONC,NUCOU,MAT,
     +                  RAPIDE,COVIRT,DESREF,NBDES,ZINT,MXREF,ITABRF,
     +                  XYZ23,XYZ33,NDIM2)
C ======================================================================
C BUT : CREATION D'UN ELEMENT TRIDIMENSIONNEL A PARTIR D'UN ELEM. BIDIM
C ======================================================================
C ENTREE :
C     NOP52 : DESCRIPTIF FORMAT NOP5 DE L'ELEMENT
C     NOP42 : TABLEAU DES COORD. DES POINTS 2D : COUCHE DE REFERENCE
C     NOP43 : TABLEAU DES COORDONNEES DU MAILLAGE TRIDIM
C     IPNPO : POINTEUR DANS LE TABLEAU NOP43 FAISANT CORRESPONDRE A UN
C             POINT DE NOP42 SON IMAGE DANS NOP43 (CORRESPONDANCE DE
C             LA COUCHE DE REFERENCE A LA COUCHE DE BASE)
C     IPNPN : POINTEUR DANS LE TABLEAU NOP43 FAISANT CORRESPONDRE A UN
C             POINT DE NOP42 SON IMAGE DANS NOP43 ( CORRESPONDANCE DE
C             LA COUCHE DE REFERENCE A LA COUCHE SUPERIEURE)
C     NP3   : NOMBRE DE POINTS CREES JUSQUE LA
C     RAPIDE : = .TRUE. --> ALGORITHME RAPIDE: PAS DE VERIF DE VOLUME
C                SINON VERIFICATION DE VOLUME DES ELEMENTS GENERES
C     COVIRT : TABLEAU DES COORDONNEES DES POINTS VIRTUELS VALABLE
C              QUAND RAPIDE = .FALSE.
C     DESREF : TABLEAU DE DESCRIPTION DES TRANSFERTS DE REFERENCES
C     NBDES  : NOMBRE DE DESCRIPTIONS DIFFERENTES
C     ZINT   : TABLEAU DES ADRESSAGE MANUELS DE Z
C     ITABRF : TABLEAU DES REFERENCES DES POINTS 2D
C     XYZ23 : FONCTION D'INTERPOLATION
C     NDIM2 : DIMENSION DE L'ESPACE 2D
C SORTIE :
C     NOP53 : DESCRIPTIF FORMAT NOP5 DE L'ELEMENT CREE
C     NOP43 : TABLEAU DES POINTS TRIDIM AUGMENTE DES NOUVEAUX POINTS
C     NCGEEL: CODE DE LA GEOMETRIE DE L'ELEMENT CREE
C             0 SI PAS D'ELEMENT CREE (DEGENERESCENCE COMPLETE)
C     LPGDN : PLUS GRANDE DIFF DE NUMEROTATION DE POINTS DANS UN ELEMENT
C     LNOP5E: LONGUEUR DE NOP53 CREE
C     NP3   : NOMBRE DE POINTS A LA FIN DE LA CONSTRUCTION
C     MXREF : MAX DES REF
C ======================================================================
C     A.GOLGOLAB INRIA   JUILLET 1988
C ======================================================================
C
      PARAMETER (EPSILO = 1.E-5)
      INTEGER M(*),NOP52(*),NOP53(*),IPNPO(*),IPNPN(*),NUCOU(3,*)
      REAL    NOP42(NDIM2,*),NOP43(3,*),COVIRT(3,*),ZINT(*),MAT(4,4,*)
      LOGICAL RAPIDE
      INTEGER NONO2(10),NONO3(20),NCGE(4),DESREF(*),ITABRF(*)
      INTEGER REFE2D
      REAL    COOR2D(3,10),COOR3D(3,20),COORSU(3,10),V(3,10),D(10),V1(3)
     +        ,V2(3),COORBA(3,20)
      EXTERNAL XYZ23,XYZ33
      DATA NCGE/2,4,6,7/
C
C === ELEMENT DE DEPART ===
      NCGE2 = NOP52(1)
      NNO2  = NOP52(4)
      DO 1 I = 1 , NNO2
         NONO2(I) = NOP52(I+4)
C                 = NUMEROTATION 2D
         NONO3(I) = IPNPO(NONO2(I))
C                 = CORRESPONDANCE 3D
    1 CONTINUE 
C
      DO 2 I = 1 , NNO2
         DO 2 J = 1 , 3
            IF ( J .NE. 3 ) THEN
               COOR2D(J,I) = NOP42(J,NONO2(I))
            ELSE IF ( NDIM2 .EQ. 3 ) THEN
               COOR2D(J,I) = NOP42(J,NONO2(I))
            ENDIF
            IF ( RAPIDE ) THEN
               COOR3D(J,I) = NOP43(J,NONO3(I))
            ELSE
               COOR3D(J,I) = COVIRT(J,NONO2(I))
               COORBA(J,I) = NOP43(J,NONO3(I))
            ENDIF
    2 CONTINUE
C === CALCUL DES COORDONNES DE LA BASE SUPERIEURE : COORSU ===
      NBDEGE = 0
C            = NOMBRE DE POINTS QUE L'ON SAIT DEGENERES
      DO 3 I = 1 , NNO2
         IF ( IPNPN(NONO2(I)) .EQ. 0 ) THEN
C           === POINT NON CONSTRUIT
            REFE2D = ITABRF(NONO2(I))
            CALL MA23FO(M,ICOU,NONO2(I),REFE2D,COOR2D(1,I),
     +                  COOR3D(1,I),COORSU(1,I),ZINT,
     +                  NBFONC,NUCOU,MAT,XYZ23,XYZ33)
            IF ( .NOT. RAPIDE ) THEN
               COVIRT(1,NONO2(I)) = COORSU(1,I)
               COVIRT(2,NONO2(I)) = COORSU(2,I)
               COVIRT(3,NONO2(I)) = COORSU(3,I)
            ENDIF
         ELSE
C           === POINT DEJA CONSTRUIT
            J = IPNPN(NONO2(I))
            COORSU(1,I) = NOP43(1,J)
            COORSU(2,I) = NOP43(2,J)
            COORSU(3,I) = NOP43(3,J)
            IF ( J .EQ. IPNPO(NONO2(I)) ) NBDEGE = NBDEGE + 1
         ENDIF
    3 CONTINUE
C === CALCUL DES VECTEURS DES ARETES VERTICALES ===
      IF ( RAPIDE ) THEN
         DO 4 I = 1 , NNO2
            DO 4 J = 1 , 3
               V(J,I) = COORSU(J,I) - COOR3D(J,I)
    4    CONTINUE
      ELSE
         DO 13 I = 1 , NNO2
            DO 13 J = 1 , 3
               V(J,I) = COORSU(J,I) - COORBA(J,I)
  13     CONTINUE
      ENDIF
C === CALCUL DES NORMES AU CARRE DE CES VECTEURS ===
      DO 5 I = 1 , NNO2
C
         IF ( RAPIDE ) THEN
C           === ALGO RAPIDE: D = DISTANCE ===
            D(I) = V(1,I)**2 + V(2,I)**2 + V(3,I)**2
         ELSE
C           === ALGO AVEC VERIF DES VOLUMES D = VOLUME POSITIF===
            IF ( NCGE2 .GT. 2 ) THEN
               IP = I - 1
               IF ( IP .EQ. 0 ) IP = NNO2
               IS = I + 1
               IF (IS .GT. NNO2 ) IS = 1
               DO 10 J = 1 , 3
                  V1(J) = COORBA(J,IP) - COORBA(J,I)
                  V2(J) = COORBA(J,IS) - COORBA(J,I)
   10          CONTINUE
               D(I) = PRDMXT(V2,V1,V(1,I))
            ELSE
               D(I) = V(1,I)**2 + V(2,I)**2 + V(3,I)**2
            ENDIF
         ENDIF
C
    5 CONTINUE
C === CALCUL DES MIN ET MAX DES NORMES ===
      DMAX = D(1)
      DMIN = DMAX
      DO 6 I = 2, NNO2
         DMAX = MAX(DMAX,D(I))
         DMIN = MIN(DMIN,D(I))
    6 CONTINUE
C === CALCUL DU RAPPORT POUR LE TEST DE DEGENERESCENCE ===
      IF ( DMAX .LE. 0. ) THEN
C        === VOLUME COMPLETEMENT DEGENERE: ON NE CREE PAS D'ELEMENTS===
         DO 11 I = 1 , NNO2
            IPNPN(NONO2(I)) = IPNPO(NONO2(I))
   11    CONTINUE
         NCGEEL = 0 
         PRINT *,' WARNING MA23EL : ELEMENT COMPLETEMENT DEGENERE',
     +            NNO2,NCGE2,EPS,DMAX,DMIN
         RETURN
      ENDIF
C
      RD = DMIN / DMAX
      IF ( RD .LT. EPS .OR. NBDEGE .NE. 0 ) THEN
C        === DEGENERESCENCE POSSIBLE ===
         IF ( NCGE2 .EQ. 4 ) THEN
C           === QUADRANGLE DEGENERE ===
            CALL MA23QU(COORBA,COORSU,NNO2,NOP52,NOP53,ICOU,NOP43,
     +      NP3,D,DMIN,DMAX,EPS,LNOP5E,NONO2,NONO3,IPNPO,IPNPN,NOEDEP)
            IF ( LNOP5E .EQ. 0 ) THEN
               DO 12 I = 1 , NNO2
                  IPNPN(NONO2(I)) = IPNPO(NONO2(I))
   12          CONTINUE
               NCGEEL = 0
         PRINT *,' WARNING MA23EL : ELEMENT QUADRANGLE DEGENERE 1',
     +            EPS,DMAX,DMIN,RD
               RETURN
            ENDIF
         PRINT *,' WARNING MA23EL : ELEMENT QUADRANGLE DEGENERE 2',
     +            EPS,DMAX,DMIN,RD
         ELSE IF ( NCGE2 .EQ. 2 ) THEN
C           === SEGMENT DEGENEREE ===
            CALL MA23SE(COORBA,COORSU,NOP52,NOP53,ICOU,NOP43,
     +      NP3,D,DMIN,DMAX,EPS,LNOP5E,NONO2,NONO3,IPNPO,IPNPN,NOEDEP)
            IF ( LNOP5E .EQ. 0 ) THEN
               DO 14 I = 1 , NNO2
                  IPNPN(NONO2(I)) = IPNPO(NONO2(I))
   14          CONTINUE
         PRINT *,' WARNING MA23EL : ELEMENT SEGMENT DEGENERE 1',
     +            EPS,DMAX,DMIN,RD
               NCGEEL = 0
               RETURN
            ENDIF
         PRINT *,' WARNING MA23EL : ELEMENT SEGMENT DEGENERE 2',
     +            EPS,DMAX,DMIN,RD
         ELSE IF ( NCGE2 .EQ. 1 ) THEN
C           === POINT DEGENERE:
            LNOP5E = 0
            IPNPN(NONO2(I)) = IPNPO(NONO2(I))
            NCGEEL = 0
            RETURN
         ELSE
            PRINT*,'DEGENERESENCE NON PROGRAMME RD = ',RD
            CALL TILT
         ENDIF
      ELSE
C        === ELEMENT NON DEGENERE ===
         NOP53(1) = NCGE(NCGE2)
         NOP53(2) = 0
C                 = PROVISOIRE
         NOP53(4) = NNO2 * 2
C        === BASE INFERIEURE ===
         DO 7 I = 1 , NNO2
            NOP53(4+I) = NONO3(I)
    7    CONTINUE
         LNOP5E = 4 + NNO2
C        === BASE SUPERIEURE ===
         DO 8 I = 1 , NNO2
            IF ( IPNPN(NONO2(I)) .EQ. 0 ) THEN
C              === ON AJOUTE LE POINT A NOP4
               NP3 = NP3 + 1
               IPNPN(NONO2(I)) = NP3
               NOP53(LNOP5E+I) = NP3
               DO 9 J = 1 , 3
                  NOP43(J,NP3) = COORSU(J,I)
    9          CONTINUE
            ELSE
               NOP53(LNOP5E+I) = IPNPN(NONO2(I))
            ENDIF
    8    CONTINUE
         LNOP5E = LNOP5E + NNO2
         IF ( NOP53(1) .EQ. 4 ) CALL SWAPI(NOP53(7),NOP53(8))
C
      ENDIF
      CALL MIMAXI(NOP53(5),NOP53(4),MINI,MAXI)
      LPGDN = MAXI - MINI
      NCGEEL = NOP53(1)
      CALL MA23RF(NOP52,NCGEEL,ICOU,DESREF,NBDES,
     +            NOP53(3),NOP53(2),NOP53(LNOP5E+1),NOEDEP,MXREF)
      LNOP5E = LNOP5E + NOP53(2)
C
      END
