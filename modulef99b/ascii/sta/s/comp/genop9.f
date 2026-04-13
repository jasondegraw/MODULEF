      SUBROUTINE GENOP9(CHOIX,IRESIN,NFOUT)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CREER LE FICHIER CONTENANT LES DONNEES DU MAILLAGE DE LA CELLULE
C IN  : CHOIX : QUINCONCE (CELLULE RECTANGULAIRE FIBRES EN QUINCONCES)
C             : RECTANGLE (CELLULE RECTANGULAIRE FIBRE AU CENTRE)
C       IRESIN: 1 (RESINE ISOTROPE); 2 (ORTHOTROPE); 3 (INCOMPRESSIBLE)
C       NFOUT : ETIQUETTE FICHIER DATA HOMOGENEISATION
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      PARAMETER (DIMU=.95)
      CHARACTER*9 CHOIX , OUINON*4
      LOGICAL ISORT , FIBCER , CHANGE
      DOUBLE PRECISION TAUXRE,LX,LY,A,B,N,X(11),Y(11),SURFAC,
     &                 TETA,PI,TAUMIN,DMAX,DMAX1,HDIST
      INTEGER IRESIN , NFOUT
      PI     = 3.14159265359D0
      IMPRIM = IINFO('I')
 1    IF(CHOIX .EQ. 'ALIGNEES ') THEN
        WRITE(IMPRIM,*) '    O--LX--O------O '
        WRITE(IMPRIM,*) '    |      |      |    Y      '
        WRITE(IMPRIM,*) '   LY      |      |    |      '
        WRITE(IMPRIM,*) '    |      |      |    |      '
        WRITE(IMPRIM,*) '    O------O------O     ---- X'
       ELSE IF(CHOIX .EQ. 'QUINCONCE') THEN
        WRITE(IMPRIM,*) '    O---LX--O-------O '
        WRITE(IMPRIM,*) '    |       |       |    Y      '
        WRITE(IMPRIM,*) '   LY   O   |   O   |    |      '
        WRITE(IMPRIM,*) '    |       |       |    |      '
        WRITE(IMPRIM,*) '    O-------O-------O     ---- X'
      END IF
      WRITE (IMPRIM,*) '-> ECARTEMENT DES FIBRES EN X = ? (LX)'
      CALL LIBRDP(LX)
      WRITE (IMPRIM,*) '-> ECARTEMENT DES FIBRES EN Y = ? (LY)'
      CALL LIBRDP(LY)
C  --- FIBRE SECTION CIRCULAIRE
 2    WRITE (IMPRIM,*) '-> FIBRE A SECTION CIRCULAIRE ? (OUI/NON)'
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,FIBCER,ISORT)
      IF (ISORT) GO TO 2
      IF ( FIBCER ) THEN
        DMAX = DIMU * MIN(LX,LY)
        IF(CHOIX .EQ. 'QUINCONCE') THEN
          DMAX1 = DIMU * .5D0 * SQRT( LX*LX + LY*LY )
          DMAX  = MIN(DMAX,DMAX1)
          SF = 2. * PI * ( DMAX*DMAX ) / 4.
        ELSE
          SF = PI * ( DMAX*DMAX ) / 4.
        END IF
        TAUMIN = ( LX*LY - SF )  / ( LX*LY )
        WRITE(IMPRIM,*) '-> TAUX DE RESINE EN VOLUME = ? ( > ',
     &        TAUMIN,')'
        CALL LIBRDP(TAUXRE)
        IF(TAUXRE .LT. TAUMIN) THEN
        WRITE(IMPRIM,*)' --------------- TAUX INCORRECTE --------------'
          WRITE(IMPRIM,*)' TAUX DE RESINE FOURNI      = ',TAUXRE
          WRITE(IMPRIM,*)' TAUX DE RESINE MINIMUM     = ',TAUMIN
          WRITE(IMPRIM,*)' ECARTEMENT DES FIBRES EN X = ',LX
          WRITE(IMPRIM,*)' ECARTEMENT DES FIBRES EN Y = ',LY
        WRITE(IMPRIM,*)' -------------- REVOIR VOS DONNEES ------------'
          GO TO 1
        END IF
        SF = LX*LY*(1.-TAUXRE)
        IF(CHOIX .EQ. 'QUINCONCE') THEN
          A = SQRT( SF / (2.*PI)  )
        ELSE
          A = SQRT( SF / PI )
        END IF
        B = A
        N = 2
C  --- FIBRE SECTION ELLIPTIQUE
      ELSE
        WRITE (IMPRIM,*) ' FIBRE A SECTION ELLIPTIQUE '
        WRITE (IMPRIM,*) '                               N       N '
        WRITE (IMPRIM,*) '                          ( X )   ( Y ) '
        WRITE (IMPRIM,*) ' ELLIPSE GENERALISEE :    (---) + (---) = 1'
        WRITE (IMPRIM,*) '                          ( A )   ( B ) '
        AM = LX * 0.47
        BM = LY * 0.47
 20     WRITE(IMPRIM,*)'-> A = ? (< ',AM,') ; B = ? (< ',BM,') ; N = ?'
        CALL LIBRDP(A)
        CALL LIBRDP(B)
        CALL LIBRDP(N)
C       **** CALCUL DU TAUX ****
        X(1) = 0.
        Y(1) = B
        SURFAC = 0.
        DO 3 I = 2 , 11
          TETA = PI / 2. * 0.1 * (I-1)
          X(I) = A * ( SIN(TETA)*SIN(TETA) )**(1./N)
          Y(I) = B * ( COS(TETA)*COS(TETA) )**(1./N)
C         ** FIBRES EN QUINCONCE : ELLIPSE NE COUPE PAS LA DIAGONALE ?
          IF (CHOIX .EQ. 'QUINCONCE') THEN
            YDIAG = LY/2.D0 * ( 1.D0 - X(I)/(LX/2.D0) )
            IF ( Y(I) .GT. YDIAG ) THEN
              AM = .9 * AM
              BM = .9 * BM
              WRITE(IMPRIM,*)' PROBLEME MAILLAGE DIMINUEZ A ET/OU B '
              GO TO 20
            END IF
          END IF
          SURFAC = SURFAC + ( X(I)-X(I-1) ) * Y(I)
     &           + .5 * ( X(I)-X(I-1) ) * ( Y(I-1)-Y(I) )
 3      CONTINUE
        IF (CHOIX .EQ. 'ALIGNEES ') TAUXRE=( LX*LY-4*SURFAC )/( LX*LY )
        IF (CHOIX .EQ. 'QUINCONCE') TAUXRE=( LX*LY-8*SURFAC )/( LX*LY )
      WRITE(IMPRIM,*)' ------------------ VOS DONNEES -----------------'
        WRITE(IMPRIM,*)' ELLIPSE A = ',A, ' ; B = ',B, ' ; N = ',N
        WRITE(IMPRIM,*)' ECARTEMENT DES FIBRES EN X = ',LX
        WRITE(IMPRIM,*)' ECARTEMENT DES FIBRES EN Y = ',LY
        WRITE(IMPRIM,*)' TAUX DE RESINE EN VOLUME   = ',TAUXRE
 4      WRITE(IMPRIM,*)'-> VOULEZ-VOUS CHANGER VOS DONNEES ? (OUI/NON)'
        CALL LIBMAJ(OUINON)
        CALL REPONS(OUINON,CHANGE,ISORT)
        IF (ISORT) GO TO 4
        IF (CHANGE) GO TO 1
      END IF
C  --- AFFINAGE DU MAILLAGE
      HDIST = .15 * MIN(LX,LY)
 44   WRITE(IMPRIM,*)'-> VOULEZ-VOUS CONTROLER L AFFINAGE DU ',
     &                  'MAILLAGE ? (OUI/NON)'
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,CHANGE,ISORT)
      IF (ISORT) GO TO 44
      IF (CHANGE) THEN
        WRITE(IMPRIM,*)' DISTANCE ENTRE DEUX POINTS = ? ( <',HDIST,' )'
        CALL LIBRDP(HDIST)
      END IF
C  --- ECRITURE SUR LE FICHIER 'DATA' HOMOGENEISATION
      REWIND(NFOUT)
      WRITE(NFOUT,*)'!LX=',LX,' !LY=',LY
      WRITE(NFOUT,*)'!A=',A,' !B=',B,' !N=',N
      WRITE(NFOUT,*)'!HDIST=',HDIST
      IF (CHOIX .EQ. 'QUINCONCE') THEN
        IF(IRESIN .NE. 3)CALL DQUINC(NFOUT)
        IF(IRESIN .EQ. 3)CALL DQUINI(NFOUT)
C        IF (CHOIX .EQ. 'ALIGNEES ') TAUXRE=( LX*LY-4*SURFAC )/( LX*LY )
      ELSE IF (CHOIX .EQ. 'ALIGNEES ') THEN
        IF(IRESIN .NE. 3)CALL DALIGC(NFOUT)
        IF(IRESIN .EQ. 3)CALL DALIGI(NFOUT)
      ENDIF
C --- ECRITURE DES CARACTERISTIQUES GEOMETRIQUES POUR IMPRESSION DONNEES
      WRITE(NFOUT,7) CHOIX
 7    FORMAT('$ DISPOSITION FIBRES + CARACTERISTIQUES GEOMETRIQUES $',
     &     /,A9,'  LX  LY  A  B  N ' )
      RETURN
      END
