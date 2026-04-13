      SUBROUTINE MA23FO(M,N,NUPOIN,NUMREF,COOR2D,COOR3D,COORSU,ZINT,
     +                  NBFONC,NUCOU,MAT,XYZ23,XYZ33)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :   PERMETTRE DE GENERER LES SECTIONS LORS DE L'APPEL DE 'MA23XX'
C  ---     PHASE D'APPEL
C  IN :
C  --
C   N      : NUMERO DE LA SECTION
C   NUPOIN : NUMERO DU POINT DE LA SURFACE PLANE DE REFERENCE
C   NUMREF : NUMERO DE REFERENCE DE CE POINT
C   COOR2D : COORDONNEES DU POINT, VU SUR LA FACE DE BASE (GLOBALE)
C   COOR3D : COORDONNEES DU POINT, VU SUR LA FACE INFERIEURE (LOCALE)
C  OUT :
C  ---
C   COORSU : COORDONNEES DU POINT APRES TRANSFORMATION
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEURS : PL GEORGE  A GOLGOLAB    INRIA 1988
C  .....................................................................
      INTEGER M(*)
      INTEGER NUCOU(3,*)
      REAL    MAT(4,4,*),COOR2D(3),COOR3D(3),COORSU(3),ZINT(0:*)
      REAL P(4)
      EXTERNAL XYZ23,XYZ33
      COMMON /TRAVA1/ NTITRE(20),IFILL1(9),IMPRE,IFILL(3)
      COMMON /UNITES/ LECTEU,IMPRIM,INTERA,NFNEWS,NFSAUV,PADUNI(27)
C
C
      DO 4 I = 1 , NBFONC
         IF ( N .GE. NUCOU(1,I) .AND. N .LE. NUCOU(2,I) ) THEN
C                    = BASE INF              = BASE SUP
C           === COUCHE LOCALISEE ===
            IFON = I
C            NBASE = NUCOU(1,I)
            NBSUP = NUCOU(2,I)
            GOTO 5
         ENDIF
    4 CONTINUE
C
      WRITE(IINFO('I'),100) N
      CALL TILT
C
    5 CONTINUE
      ITYPE = NUCOU(3,IFON)
C
      IF ( ITYPE .EQ. -1 ) THEN
C        ===   TYPE TRANSFORMATION LINEAIRE DEFINIE PAR UNE MATRICE :
         IF ( IMPRE .EQ. 10 .AND. NUPOIN .EQ. 1 ) THEN
            WRITE(IMPRIM,301) N
         ENDIF
         P(1) = COOR3D(1)
         P(2) = COOR3D(2)
         P(3) = COOR3D(3)
         P(4) = 1.
         CALL TRSFO1(P,MAT(1,1,IFON))
         COORSU(1) = P(1)
         COORSU(2) = P(2)
         COORSU(3) = P(3)
         RETURN
C
      ELSE IF ( ITYPE .EQ. -2 ) THEN
C        ===   FONCTION UTILISATEUR XYZ23 GLOBALE :
         IF ( IMPRE .EQ. 10 .AND. NUPOIN .EQ. 1 ) THEN
            WRITE(IMPRIM,302) N
         ENDIF
         X = COOR2D(1)
         Y = COOR2D(2)
C         Z = COOR2D(3)
         CALL XYZ23(N,NUPOIN,NUMREF,X,Y,X3,Y3,Z3)
         COORSU(1) = X3
         COORSU(2) = Y3
         COORSU(3) = Z3
C
      ELSE IF ( ITYPE .EQ. -3 ) THEN
C        ===   FONCTION UTILISATEUR XYZ33 LOCALE :
         IF ( IMPRE .EQ. 10 .AND. NUPOIN .EQ. 1 ) THEN
            WRITE(IMPRIM,303) N
         ENDIF
         X = COOR3D(1)
         Y = COOR3D(2)
         Z = COOR3D(3)
         CALL XYZ33(N,NUPOIN,NUMREF,X,Y,Z,X3,Y3,Z3)
         COORSU(1) = X3
         COORSU(2) = Y3
         COORSU(3) = Z3
C
      ELSE IF ( ITYPE .EQ. -4 ) THEN
C        ===   TRANSLATION MANUELLE :
         IF ( IMPRE .EQ. 10 .AND. NUPOIN .EQ. 1 ) THEN
            WRITE(IMPRIM,304) N
         ENDIF
         COORSU(1) = COOR3D(1)
         COORSU(2) = COOR3D(2)
         COORSU(3) = ZINT(N)
C
      ELSE IF ( ITYPE .EQ. -5 ) THEN
C        ===   INTERPOLATION AUTOMATIQUE VIA XYZ23 :
         IF ( IMPRE .EQ. 10 .AND. NUPOIN .EQ. 1 ) THEN
            WRITE(IMPRIM,305) N
         ENDIF
         X = COOR2D(1)
         Y = COOR2D(2)
C         Z = COOR2D(3)
         CALL XYZ23(N,NUPOIN,NUMREF,X,Y,X3,Y3,Z3)
         XP = COOR3D(1)
         YP = COOR3D(2)
         ZP = COOR3D(3)
         DIV = FLOAT(NBSUP - N + 1)
         RAP = 1./DIV
         DX = (X3 - XP)*RAP
         DY = (Y3 - YP)*RAP
         DZ = (Z3 - ZP)*RAP
         COORSU(1) = XP + DX
         COORSU(2) = YP + DY
         COORSU(3) = ZP + DZ
C
      ELSE IF ( ITYPE .EQ. -6 ) THEN
C        ===   INTERPOLATION MANUELLE VIA XYZ23 :
         IF ( IMPRE .EQ. 10 .AND. NUPOIN .EQ. 1 ) THEN
            WRITE(IMPRIM,306) N
         ENDIF
         X = COOR2D(1)
         Y = COOR2D(2)
C         Z = COOR2D(3)
         CALL XYZ23(N,NUPOIN,NUMREF,X,Y,X3,Y3,Z3)
         XP = COOR3D(1)
         YP = COOR3D(2)
         ZP = COOR3D(3)
         RAP = (ZINT(N)-ZP) / (Z3 - ZP)
         DX = (X3 - XP)*RAP
         DY = (Y3 - YP)*RAP
         COORSU(1) = XP + DX
         COORSU(2) = YP + DY
         COORSU(3) = ZINT(N)
C
      ELSE IF ( ITYPE .EQ. 3 ) THEN
C        ===   FONCTION UTILISATEUR LOCALE XYZ33 INTERPRETEE :
         IF ( IMPRE .EQ. 10 .AND. NUPOIN .EQ. 1 ) THEN
            WRITE(IMPRIM,308) N
         ENDIF
         X = COOR3D(1)
         Y = COOR3D(2)
         Z = COOR3D(3)
         CALL XYZ233(M,IFON,X,Y,Z,X3,Y3,Z3)
         COORSU(1) = X3
         COORSU(2) = Y3
         COORSU(3) = Z3
C
      ELSE IF ( ITYPE .EQ. 2 ) THEN
C        ===   FONCTION UTILISATEUR GLOBALE XYZ23 INTERPRETEE :
         IF ( IMPRE .EQ. 10 .AND. NUPOIN .EQ. 1 ) THEN
            WRITE(IMPRIM,307) N
         ENDIF
         X = COOR2D(1)
         Y = COOR2D(2)
         Z = COOR2D(3)
         CALL XYZ232(M,IFON,N,X,Y,Z,X3,Y3,Z3)
         COORSU(1) = X3
         COORSU(2) = Y3
         COORSU(3) = Z3
C
      ELSE IF ( ITYPE .EQ. 5 ) THEN
C        ===   INTERPOLATION AUTOMATIQUE VIA XYZ23 INTERPRETEE :
         IF ( IMPRE .EQ. 10 .AND. NUPOIN .EQ. 1 ) THEN
            WRITE(IMPRIM,309) N
         ENDIF
         X = COOR2D(1)
         Y = COOR2D(2)
         Z = COOR2D(3)
         CALL XYZ232(M,IFON,N,X,Y,Z,X3,Y3,Z3)
         XP = COOR3D(1)
         YP = COOR3D(2)
         ZP = COOR3D(3)
         DIV = FLOAT(NBSUP - N + 1)
         RAP = 1./DIV
         DX = (X3 - XP)*RAP
         DY = (Y3 - YP)*RAP
         DZ = (Z3 - ZP)*RAP
         COORSU(1) = XP + DX
         COORSU(2) = YP + DY
         COORSU(3) = ZP + DZ
C
      ELSE IF ( ITYPE .EQ. 6 ) THEN
C        ===   INTERPOLATION MANUELLE VIA XYZ23 INTERPRETEE :
         IF ( IMPRE .EQ. 10 .AND. NUPOIN .EQ. 1 ) THEN
            WRITE(IMPRIM,310) N
         ENDIF
         X = COOR2D(1)
         Y = COOR2D(2)
         Z = COOR2D(3)
         CALL XYZ232(M,IFON,N,X,Y,Z,X3,Y3,Z3)
         XP = COOR3D(1)
         YP = COOR3D(2)
         ZP = COOR3D(3)
         RAP = (ZINT(N)-ZP) / (Z3 - ZP)
         DX = (X3 - XP)*RAP
         DY = (Y3 - YP)*RAP
         COORSU(1) = XP + DX
         COORSU(2) = YP + DY
         COORSU(3) = ZINT(N)
C
      ELSE
         WRITE(IMPRIM,200) ITYPE
         CALL TILT
      ENDIF
C
C 100 FORMAT(' %% ERROR MA23FO : FOR LAYER NUMBER  ',I6)                #GB
C 200 FORMAT(' %% ERROR MA23FO : TRANSFORMATION TYPE ',I6,              #GB
C    +       ' UNKNOWN')                                                #GB
C 301 FORMAT(' >> CONSTRUCTION OF SECTION ',I6,                         #GB
C    +' VIA A MATRIX')                                                  #GB
C 302 FORMAT(' >> CONSTRUCTION OF SECTION ',I6,                         #GB
C    +' VIA SUBROUTINE XYZ23')                                          #GB
C 303 FORMAT(' >> CONSTRUCTION OF SECTION ',I6,                         #GB
C    +' VIA SUBROUTINE XYZ33')                                          #GB
C 304 FORMAT(' >> CONSTRUCTION OF SECTION ',I6,                         #GB
C    +' VIA MANUAL TRANSLATION')                                        #GB
C 305 FORMAT(' >> CONSTRUCTION OF SECTION ',I6,                         #GB
C    +' VIA AUTO INTERPOLATION AND SUBROUTINE XYZ23')                   #GB
C 306 FORMAT(' >> CONSTRUCTION OF SECTION ',I6,                         #GB
C    +' VIA MANUAL INTERPOLATION AND SUBROUTINE XYZ23')                 #GB
C 307 FORMAT(' >> CONSTRUCTION OF SECTION ',I6,                         #GB
C    +' VIA XYZ23 BY FUNCTION PARSER ')                                 #GB
C 308 FORMAT(' >> CONSTRUCTION OF SECTION ',I6,                         #GB
C    +' VIA XYZ33 BY FUNCTION PARSER')                                  #GB
C 309 FORMAT(' >> CONSTRUCTION OF SECTION ',I6,                         #GB
C    +' VIA AUTO INTERPOLATION AND XYZ23 BY FUNCTION PARSER ')          #GB
C 310 FORMAT(' >> CONSTRUCTION OF SECTION ',I6,                         #GB
C    +' VIA MANUAL INTERPOLATION AND XYZ23 BY FUNCTION PARSER')         #GB
C
  100 FORMAT(' %% ERREUR MA23FO : POUR LA COUCHE NUMERO  ',I6)          #F
  200 FORMAT(' %% ERREUR MA23FO : TRANSFORMATION DE TYPE ',I6,          #F
     +       ' INCONNUE')                                               #F
  301 FORMAT(' >> CONSTRUCTION DE LA SECTION ',I6,                      #F
     +' VIA UNE MATRICE         ')                                      #F
  302 FORMAT(' >> CONSTRUCTION DE LA SECTION ',I6,                      #F
     +' VIA LA SUBROUTINE XYZ23 ')                                      #F
  303 FORMAT(' >> CONSTRUCTION DE LA SECTION ',I6,                      #F
     +' VIA LA SUBROUTINE XYZ33 ')                                      #F
  304 FORMAT(' >> CONSTRUCTION DE LA SECTION ',I6,                      #F
     +' VIA TRANSLATION MANUELLE')                                      #F
  305 FORMAT(' >> CONSTRUCTION DE LA SECTION ',I6,                      #F
     +' VIA INTERPOLATION AUTO ET LA SUBROUTINE XYZ23 ')                #F
  306 FORMAT(' >> CONSTRUCTION DE LA SECTION ',I6,                      #F
     +' VIA INTERPOLATION MANU ET LA SUBROUTINE XYZ23 ')                #F
  307 FORMAT(' >> CONSTRUCTION DE LA SECTION ',I6,                      #F
     +' VIA XYZ23 INTERPRETEE   ')                                      #F
  308 FORMAT(' >> CONSTRUCTION DE LA SECTION ',I6,                      #F
     +' VIA XYZ33 INTERPRETEE ')                                        #F
  309 FORMAT(' >> CONSTRUCTION DE LA SECTION ',I6,                      #F
     +' VIA INTERPOLATION AUTO ET XYZ23 INTERPRETEE ')                  #F
  310 FORMAT(' >> CONSTRUCTION DE LA SECTION ',I6,                      #F
     +' VIA INTERPOLATION MANU ET XYZ23 INTERPRETEE   ')                #F
C
      END
