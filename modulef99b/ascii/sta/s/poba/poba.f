      SUBROUTINE POBA(M,XM,DM,NFPOBA)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  + BUT : GENERATION DU FICHIER NFPOBA DES VALEURS DES POLYNOMES    +
C  + ---   ET DE LEURS DERIVEES AUX POINTS D INTEGRATION NUMERIQUE   +
C  +     DES ELEMENTS FINIS DE TABLEAUX ENCOMBRANTS.                 +
C  +     CE PROGRAMME DOIT ETRE EXECUTE AVANT TOUT APPEL A UN TEL    +
C  +     ELEMENT FINI SOUS PEINE D ERREUR.......                     +
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    PROGRAMMEUR :   A PERRONNET 82   D STEER 89
C  ...................................................................
      INTEGER M(*)
      REAL XM(*)
      DOUBLE PRECISION DM(*)
      DOUBLE PRECISION RAC,D,DD,S
      DOUBLE PRECISION DPXYZ(1200),POLYPI(27,50),DPOLYP(3,27,50),
     +                 TRP1(2,2,3),TRP2(3,3,6),D2POLY(6*27*50),
     +                 QUQ1(2,2,4),QUQ2(3,3,8),QCQ2(3,3,9)
      DOUBLE PRECISION POTEP1(1), COTEP1(3,1)
C      DOUBLE PRECISION POTEP3(5), COTEP3(3,5)
      DOUBLE PRECISION POTEP5(15),COTEP5(3,15),
     +                 POTRP1(1), COTRP1(2,1),
     +                 POTRP2(3), COTRP2(2,3),
     +                 POTRP5(7), COTRP5(2,7)
      DOUBLE PRECISION POHEQ3(8), COHEQ3(3,8),
     +                 POHEQ5(27),COHEQ5( 3,27)
      DOUBLE PRECISION POQUQ3(4), COQUQ3(2,4),
     +                 POQUQ5( 9),COQUQ5( 2,9)
      DOUBLE PRECISION POSEP3(2), COSEP3(2),
     +                 POSEP5( 3),COSEP5( 3)
      DOUBLE PRECISION POPER2( 6),COPER2( 3,6),
     +                 POPER5(21),COPER5( 3,21)
      CHARACTER*4 CHAR4
      CHARACTER*80 NOMDON,NOMPOB,KINFO
      DIMENSION ITA(4,63)
      COMMON/ELFINI/NELFI(256)
      EQUIVALENCE (NELFI(1),NBTAST),(NELFI(2),NODEPA),
     +            (NELFI(3),ITA(1,1))
         DATA    TRP1 /
     &        1D0 , -1D0 , -1D0 ,  0D0 ,
     &        0D0 ,  1D0 ,  0D0 ,  0D0 ,
     &        0D0 ,  0D0 ,  1D0 ,  0D0 /
         DATA    TRP2 /
     +        1. , -3. , 2. , -3. , 4. , 0. , 2. , 0. , 0. ,
     +        0. , -1. , 2. ,  0. , 0. , 0. , 0. , 0. , 0. ,
     +        0. ,  0. , 0. , -1. , 0. , 0. , 2. , 0. , 0. ,
     +        0. ,  4. ,-4. ,  0. ,-4. , 0. , 0. , 0. , 0. ,
     +        0. ,  0. , 0. ,  0. , 4. , 0. , 0. , 0. , 0. ,
     +        0. ,  0. , 0. ,  4. ,-4. , 0. ,-4. , 0. , 0./
         DATA    QUQ1 /
     &        1D0 , -1D0 , -1D0 ,  1D0 ,
     &        0D0 ,  1D0 ,  0D0 , -1D0 ,
     &        0D0 ,  0D0 ,  0D0 ,  1D0 ,
     &        0D0 ,  0D0 ,  1D0 , -1D0 /
c
c        QUQ2 : Q'2 en 2d
c        -----------------
         DATA    QUQ2 /
     &      1D0 , -3D0 ,  2D0 , -3D0 ,  5D0 , -2D0 ,  2D0 , -2D0 , 0D0 ,
     &      0D0 , -1D0 ,  2D0 ,  0D0 , -1D0 , -2D0 ,  0D0 ,  2D0 , 0D0 ,
     &      0D0 ,  0D0 ,  0D0 ,  0D0 , -3D0 ,  2D0 ,  0D0 ,  2D0 , 0D0 ,
     &      0D0 ,  0D0 ,  0D0 , -1D0 , -1D0 ,  2D0 ,  2D0 , -2D0 , 0D0 ,
     &      0D0 ,  4D0 , -4D0 ,  0D0 , -4D0 ,  4D0 ,  0D0 ,  0D0 , 0D0 ,
     &      0D0 ,  0D0 ,  0D0 ,  0D0 ,  4D0 ,  0D0 ,  0D0 , -4D0 , 0D0 ,
     &      0D0 ,  0D0 ,  0D0 ,  0D0 ,  4D0 , -4D0 ,  0D0 ,  0D0 , 0D0 ,
     &      0D0 ,  0D0 ,  0D0 ,  4D0 , -4D0 ,  0D0 , -4D0 ,  4D0 , 0D0 /
c
c        QCQ2 : Q2 complet en 2d
c        ------------------------
      DATA    QCQ2 /
     +      1.0 , -3.0 ,  2.0 , -3.0 ,  9.0 , -6.0 ,  2.0 , -6.0 , 4.0 ,
     +      0.0 , -1.0 ,  2.0 ,  0.0 ,  3.0 , -6.0 ,  0.0 , -2.0 , 4.0 ,
     +      0.0 ,  0.0 ,  0.0 ,  0.0 ,  1.0 , -2.0 ,  0.0 , -2.0 , 4.0 ,
     +      0.0 ,  0.0 ,  0.0 , -1.0 ,  3.0 , -2.0 ,  2.0 , -6.0 , 4.0 ,
     +      0.0 ,  4.0 , -4.0 ,  0.0 ,-12.0 , 12.0 ,  0.0 ,  8.0 ,-8.0 ,
     +      0.0 ,  0.0 ,  0.0 ,  0.0 , -4.0 ,  8.0 ,  0.0 ,  4.0 ,-8.0 ,
     +      0.0 ,  0.0 ,  0.0 ,  0.0 , -4.0 ,  4.0 ,  0.0 ,  8.0 ,-8.0 ,
     +      0.0 ,  0.0 ,  0.0 ,  4.0 ,-12.0 ,  8.0 , -4.0 , 12.0 ,-8.0 ,
     +      0.0 ,  0.0 ,  0.0 ,  0.0 , 16.0 ,-16.0 ,  0.0 ,-16.0 ,16.0 /
C
  900 FORMAT(/' FIN NORMALE ( POBA ) :',//,
     +     12X,'  NOMBRE DE TABLEAUX  (NBTAST) : ',I6,/,
     +     12X,'  NOMBRE DE PAGES     (NODEPA) : ',I6,/,
     +     12X,'  DESCRIPTION DES TABLEAUX : ',/,14X,24('-'),/,
     +     3(1X,A4,I7,2I5,4X))
  100 FORMAT(/' LE TABLEAU ',A4,'  D''ADRESSE ',I7,' A ',I6,' MOTS ',
     +       ' SA PREMIERE PAGE EST ',I6/(6G13.5))
  101 FORMAT(/' LE TABLEAU ',A4,'  D''ADRESSE ',I7,' A ',I6,' MOTS ',
     +       ' SA PREMIERE PAGE EST ',I6/1X,2I6,5G13.5/(6G13.5))
  104 FORMAT(/' LE TABLEAU ',A4,'  D''ADRESSE ',I7,' A ',I6,' MOTS ',
     +       ' SA PREMIERE PAGE EST ',I6/1X,4I6,4G13.5/(6G13.5))
C
C
      IMPRIM = IINFO('IMPRIMANTE')
      WRITE (IMPRIM,*) 'NOM DU FICHIER DE DONNEES ?'
      CALL LIBCAR(NOMDON)
c     si le nom est lu
c     ------------------
      WRITE (IMPRIM,*) 'NOM DU FICHIER POBA ?'
      CALL LIBCAR(NOMPOB)
c     si le nom est donne par kinfo (ecrase l'ancien!)
c      NOMPOB = KINFO('POBA')
      WRITE (IMPRIM,*) 'NOM DU FICHIER POBA : '
      WRITE (IMPRIM,*) NOMPOB
C     ------------   OUVERTURE DU FICHIER DE DONNEES   ------------
      CALL OUVRIS(10,NOMDON,'OLD',0)
      CALL LECTEU(10)
C     ------------   OUVERTURE DU FICHIER POBA   -------------------
      CALL TRUNIT(NFPOBA)
      NFPOBA = -NFPOBA
      NBPAGE = 200
      LPAGE  = 256
      CALL OUVRIS(-NFPOBA,NOMPOB,'DIRECT',LPAGE*IINFO('RECL'))
      CALL DEFDIR(-NFPOBA,NBPAGE,LPAGE,M)
C
C     INITIALISATION DU COMMON/ELFINI/ ET PROTECTION DANS LA PAGE 1
C
      NOPAG = 1
      DO 501 I=1,256
         NELFI(I) = 0
  501 CONTINUE
      DO 502 J=1,63
         ITA(1,J) = ICHAR4('VIDE')
  502 CONTINUE
      NELFI(255) = ICHAR4('VIDE')
      CALL ECRDIR(-NFPOBA,1,NELFI)
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     +++++            LES FORMULES D INTEGRATION NUMERIQUE        +++++
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C     ==================================================================
C     CALCUL DES POIDS ET COORDONNEES D UNE FORMULE D INTEGRATION
C     DE GAUSS-LEGENDRE
C     A 2 POINTS SUR LE SEGMENT UNITE EXACTE POUR P3
C     ==================================================================
C
      RAC       = 0.5D0 / DSQRT(3.D0)
      POSEP3(1) = 0.5D0
      POSEP3(2) = 0.5D0
      COSEP3(1) = 0.5D0 - RAC
      COSEP3(2) = 0.5D0 + RAC
C
C     ==================================================================
C     CALCUL DES POIDS ET COORDONNEES D UNE FORMULE D INTEGRATION
C     DE GAUSS-LEGENDRE
C     A NPISE5=3 POINTS SUR LE SEGMENT UNITE EXACTE POUR P5
C     ==================================================================
C
      RAC       = 0.5D0 * DSQRT(3.D0 / 5.D0)
      POSEP5(1) = 5.0D0 / 18.D0
      POSEP5(2) = 8.0D0 / 18.D0
      POSEP5(3) = POSEP5(1)
      COSEP5(1) = 0.5D0 - RAC
      COSEP5(2) = 0.5D0
      COSEP5(3) = 0.5D0 + RAC
C     ==================================================================
C     CALCUL DES POIDS ET COORDONNEES D UNE FORMULE D INTEGRATION
C     A NPI=1 POINTS SUR LE TRIANGLE UNITE EXACTE POUR
C     ==================================================================
C
C     LES COORDONNEES
C     ---------------
C
      COTRP1(1,1)  = 1.D0 /3.D0
      COTRP1(2,1)  = COTRP1(1,1)
      POTRP1(1)  = 1.D0 / 2.D0
C     ==================================================================
C     CALCUL DES POIDS ET COORDONNEES D UNE FORMULE D INTEGRATION
C     A NPI=3 POINTS SUR LE TRIANGLE UNITE EXACTE POUR P2
C     ==================================================================
C
C     LES COORDONNEES
C     ---------------
C
      COTRP2(1,1)  = 1.D0 / 6.D0
      COTRP2(2,1)  = COTRP2(1,1)
      COTRP2(1,2)  = 2.D0 / 3.D0
      COTRP2(2,2)  = COTRP2(1,1)
      COTRP2(1,3)  = COTRP2(1,1)
      COTRP2(2,3)  = COTRP2(1,2)
C
C     LES POIDS
C     ---------
C
      POTRP2(1)  = 1.D0 / 6.D0
      POTRP2(2)  = POTRP2(1)
      POTRP2(3)  = POTRP2(1)
C     ==================================================================
C     CALCUL DES POIDS ET COORDONNEES D UNE FORMULE D INTEGRATION
C     A NPITR5=7 POINTS SUR LE TRIANGLE UNITE EXACTE POUR P5
C     ==================================================================
C
      RAC = SQRT(15.D0)
C
C     LES COORDONNEES
C     ---------------
C
      COTRP5(1,1)  = (6.0 -        RAC) / 21.0
      COTRP5(2,1)  = COTRP5(1,1)
      COTRP5(1,2)  = (9.0 + 2.0 * RAC) / 21.0
      COTRP5(2,2)  = COTRP5(1,1)
      COTRP5(1,3)  = COTRP5(1,1)
      COTRP5(2,3)  = COTRP5(1,2)
      COTRP5(1,4)  = (6.0 +        RAC) / 21.0
      COTRP5(2,4)  = (9.0 - 2.0 * RAC) / 21.0
      COTRP5(1,5)  = COTRP5(1,4)
      COTRP5(2,5)  = COTRP5(1,4)
      COTRP5(1,6)  = COTRP5(2,4)
      COTRP5(2,6)  = COTRP5(1,4)
      COTRP5(1,7)  = 1.0 / 3.0
      COTRP5(2,7)  = COTRP5(1,7)
C
C     LES POIDS
C     ---------
C
      POTRP5(1)  = (155.0 - RAC) / 2400.0
      POTRP5(2)  = POTRP5(1)
      POTRP5(3)  = POTRP5(1)
      POTRP5(4)  = (155.0 + RAC) / 2400.0
      POTRP5(5)  = POTRP5(4)
      POTRP5(6)  = POTRP5(4)
      POTRP5(7)  = 9.0 / 80.0
C     ==================================================================
C     CALCUL DES POIDS ET COORDONNEES D UNE FORMULE D INTEGRATION
C     A NPI=4 POINTS SUR LE QUADRANGLE UNITE , EXACTE POUR Q3
C     ==================================================================
C
C     LES COORDONNEES COQUQ3 ET LES POIDS POQUQ3
C     ------------------------------------------
C
      L = 0
           DO 99 I=1,2
                DO 90 J=1,2
                L = L + 1
                POQUQ3( L )  = POSEP3(I) * POSEP3(J)
                COQUQ3(1,L)  = COSEP3(J)
                COQUQ3(2,L)  = COSEP3(I)
   90           CONTINUE
   99       CONTINUE
C
C     PERMUTATION DES POINTS 3 ET 4
C
           DO 105 I=1,2
           D           = COQUQ3(I,3)
           COQUQ3(I,3) = COQUQ3(I,4)
           COQUQ3(I,4) = D
  105      CONTINUE
C     ==================================================================
C     CALCUL DES POIDS ET COORDONNEES D UNE FORMULE D INTEGRATION
C     A NPI=9 POINTS SUR LE QUADRANGLE UNITE EXACTE POUR Q5
C     ==================================================================
C
C     LES COORDONNEES COQUQ5 ET LES POIDS POQUQ5
C     ------------------------------------------
C
      L = 0
           DO 120 I=1,3
                DO 110 J=1,3
                L = L + 1
                POQUQ5( L ) = POSEP5(I) * POSEP5(J)
                COQUQ5(1,L) = COSEP5(J)
                COQUQ5(2,L) = COSEP5(I)
  110           CONTINUE
  120      CONTINUE
C     ==================================================================
C     CALCUL DES POIDS ET COORDONNEES D UNE FORMULE D INTEGRATION
C     A NPI=1 POINTS SUR LE TETRAEDRE UNITE EXACTE POUR P1
C     ==================================================================
C
      POTEP1(1)=1./6.
      COTEP1(1,1)=1./4.
      COTEP1(2,1)=1./4.
      COTEP1(3,1)=1./4.
C     ==================================================================
C     CALCUL DES POIDS ET COORDONNEES D UNE FORMULE D INTEGRATION
C     A NPI=5 POINTS SUR LE TETRAEDRE UNITE EXACTE POUR P3
C     ==================================================================
C
C      POTEP3(1)=-4./30.
C      COTEP3(1,1)=1./4.
C      COTEP3(2,1)=1./4.
C      COTEP3(3,1)=1./4.
C      DO 290 K=2,5
C      POTEP3(K)=9./120.
C      COTEP3(1,K)=1./6.
C      COTEP3(2,K)=1./6.
C      COTEP3(3,K)=1./6.
C 290  CONTINUE
C      COTEP3(1,3)=1./2.
C      COTEP3(2,4)=1./2.
C      COTEP3(3,5)=1./2.
C
C
C     CALCUL DES POIDS ET COORDONNEES D UNE FORMULE D INTEGRATION
C     A NPI= 6 POINTS SUR LE PENTAEDRE UNITE EXACTE POUR R1-2?
C     ==================================================================
C
      L = 0
           DO 312 J=1,2
                DO 311 I=1,3
                L = L + 1
                POPER2( L ) = POTRP2(I) * POSEP3(J)
                COPER2(1,L) = COTRP2(1,I)
                COPER2(2,L) = COTRP2(2,I)
                COPER2(3,L) = COSEP3( J )
  311           CONTINUE
  312      CONTINUE
C     ==================================================================
C     CALCUL DES POIDS ET COORDONNEES D UNE FORMULE D INTEGRATION
C     A NPI=15 POINTS SUR LE TETRAEDRE UNITE EXACTE POUR P5
C     ==================================================================
C
      POTEP5(1)   = 8./405.
      COTEP5(1,1) = 0.25
      COTEP5(2,1) = 0.25
      COTEP5(3,1) = 0.25
C
      RAC         =SQRT(15.)
C
      D           = (7. - RAC)/34.
      DD          = (13. + 3. * RAC)/34.
      S           = (2665. + 14. * RAC)/226800.
      J           = 0
C
  295      CONTINUE
           K             = J + 2
           POTEP5(K)     = S
           COTEP5(1,K)   = D
           COTEP5(2,K)   = D
           COTEP5(3,K)   = D
           K             = J + 3
           POTEP5(K)     = S
           COTEP5(1,K)   = DD
           COTEP5(2,K)   = D
           COTEP5(3,K)   = D
           K             = J + 4
           POTEP5(K)     = S
           COTEP5(1,K)   = D
           COTEP5(2,K)   = DD
           COTEP5(3,K)   = D
           K             = J + 5
           POTEP5(K)     = S
           COTEP5(1,K)   = D
           COTEP5(2,K)   = D
           COTEP5(3,K)   = DD
C
      IF( J .EQ. 4 ) GOTO 303
      D  = (7. + RAC) / 34.
      DD = (13. - 3. * RAC) / 34.
      S  = (2665. - 14. * RAC) / 226800.
      J  = 4
      GOTO 295
C
  303 D  = (10. - 2 * RAC) / 40.
      DD = (10. + 2 * RAC) / 40.
      S  = 5. / 567.
C
           DO 310 I=10,15
           POTEP5(I) = S
  310      CONTINUE
      COTEP5(1,10) = D
      COTEP5(2,10) = DD
      COTEP5(3,10) = DD
      COTEP5(1,11) = D
      COTEP5(2,11) = D
      COTEP5(3,11) = DD
      COTEP5(1,12) = DD
      COTEP5(2,12) = D
      COTEP5(3,12) = D
      COTEP5(1,13) = DD
      COTEP5(2,13) = DD
      COTEP5(3,13) = D
      COTEP5(1,14) = DD
      COTEP5(2,14) = D
      COTEP5(3,14) = DD
      COTEP5(1,15) = D
      COTEP5(2,15) = DD
      COTEP5(3,15) = D
C
C     ==================================================================
C     CALCUL DES POIDS ET COORDONNEES D UNE FORMULE D INTEGRATION
C     A NPI= 8 POINTS SUR L HEXAEDRE UNITE EXACTE POUR Q3
C     ==================================================================
C
      L = 0
           DO 333 K=1,2
                DO 332 J=1,2
                     DO 331 I=1,2
                     L = L + 1
                     POHEQ3( L ) = POSEP3(I) * POSEP3(J) * POSEP3(K)
                     COHEQ3(1,L) = COSEP3(I)
                     COHEQ3(2,L) = COSEP3(J)
                     COHEQ3(3,L) = COSEP3(K)
  331                CONTINUE
  332           CONTINUE
  333      CONTINUE
C
C
C     ==================================================================
C     CALCUL DES POIDS ET COORDONNEES D UNE FORMULE D INTEGRATION
C     A NPI=27 POINTS SUR L HEXAEDRE UNITE EXACTE POUR Q5
C     ==================================================================
C
      L = 0
           DO 360 K=1,3
                DO 350 J=1,3
                     DO 340 I=1,3
                     L = L + 1
                     POHEQ5( L ) = POSEP5(I) * POSEP5(J) * POSEP5(K)
                     COHEQ5(1,L) = COSEP5(I)
                     COHEQ5(2,L) = COSEP5(J)
                     COHEQ5(3,L) = COSEP5(K)
  340                CONTINUE
  350           CONTINUE
  360      CONTINUE
C     ==================================================================
C     CALCUL DES POIDS ET COORDONNEES D UNE FORMULE D INTEGRATION
C     A NPI=21 POINTS SUR LE PENTAEDRE UNITE EXACTE POUR R5
C     ==================================================================
C
      L = 0
           DO 330 J=1,3
                DO 320 I=1,7
                L = L + 1
                POPER5(L)   = POTRP5(I) * POSEP5(J)
                COPER5(1,L) = COTRP5(1,I)
                COPER5(2,L) = COTRP5(2,I)
                COPER5(3,L) = COSEP5( J )
  320           CONTINUE
  330      CONTINUE
C=====================================================
C LES TABLEAUX SUIVANTS SONT EN DOUBLE PRECISION
C=====================================================
       NTYR  = 2
       NTYD   = IINFO('REEL2')
       CALL TYPMOT(NTYD,NBREMO)
C TABLEAUX POUR LES ELEMENTS 2D ET 3D
C    ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C POUR TOUS LES TABLEAUX SUIVANTS :
C        ON STOCKE  SUCCESSIVEMENT :
C           NBVAR   : NOMBRE DE VARIABLE ICI 3 X ,Y ,Z
C           NDE     : DEGRE DES POLYNOMES
C           NBPOLY  : NOMBRE DE POLYNOMES DE BASE  ( 4 )
C           NPI     : NOMBRE DE POINTS D INTEGRATION ( 9 ) ( SURFACE)
C           POIDS   : LES NPI POIDS DE LA FORMULE DE GAUSS
C           POL     : POL(I,K)   : I=1,NBPOLY  ET K=1,NPI
C                    VALEURS DES NBPOLY POLYNOMES DE BASE AUX NPI POINTS
C           DP      : DP(J,I,K)  : J=1,2  I ET K COMME CI-DESSUS
C                    VALEURS DES DERIVES DES NBPOLY POLYNOMES DE BASE
C                    AUX NPI POINTS
C                    I = 1 ==> DP./ DX        I = 2 ==> DP./ DY
C
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     TRIANGLE P1-LAGRANGE .LES POLYNOMES ET LEURS DERIVEES
C     --------------------- SONT CALCULES AUX 3 POINTS D UNE
C                           FORMULE D INTEGRATION NUMERIQUE
C                           EXACTE POUR LES POLYNOMES P2
C                           DERIVEES DES POLYNOMES AUX POINTS D
C                           INTEGRATION DES 3 COTES
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CALL SUPOBN(M,M,'2P12',NFPOBA,LPAGE,NOPAG,
     &            2,1,1,1,0,
     &            1,3,3,POTRP2,COTRP2,TRP1,DPXYZ,
     &            POLYPI,DPOLYP,D2POLY)
C
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     TRIANGLE P1 LAGRANGE : LES POLYNOMES ET LEURS DERIVEES
C     ----------------------  SONT CALCULES AU BARYCENTRE .
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CALL SUPOBN(M,M,'2P13',NFPOBA,LPAGE,NOPAG,
     &            2,1,1,1,0,
     &            1,3,1,POTRP1,COTRP1,TRP1,DPXYZ,
     &            POLYPI,DPOLYP,D2POLY)
C
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     TRIANGLE P2 LAGRANGE LES POLYNOMES ET LEURS DERIVEES
C     --------------------- SONT CALCULES AUX  7  POINTS D UNE
C                           FORMULE D INTEGRATION NUMERIQUE
C                           EXACTE POUR LES POLYNOMES P3
C                           DERIVEES DES POLYNOMES AUX POINTS D
C                           INTEGRATION DES 3 COTES
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
      CALL SUPOBN(M,M,'2P23',NFPOBA,LPAGE,NOPAG,
     &            2,1,1,1,0,
     &            1,3,7,POTRP5,COTRP5,TRP1,DPXYZ,
     &            POLYPI,DPOLYP,D2POLY)
C
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     TRIANGLE P2-LAGRANGE .LES POLYNOMES ET LEURS DERIVEES
C     --------------------- SONT CALCULES AUX 7 POINTS D UNE
C                           FORMULE D INTEGRATION NUMERIQUE
C                           EXACTE POUR LES POLYNOMES P5
C                           DERIVEES DES POLYNOMES AUX POINTS D
C                           INTEGRATION DES 3 COTES
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
      CALL SUPOBN(M,M,'2P25',NFPOBA,LPAGE,NOPAG,
     +            2,1,1,1,0,
     +            2,6,7,POTRP5,COTRP5,TRP2,DPXYZ,
     +            POLYPI,DPOLYP,D2POLY)
C
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     QUADRANGLE Q2 LAGRANGE LES POLYNOMES ET LEURS DERIVEES
C     --------------------- SONT CALCULES AUX 4 POINTS D UNE
C                           FORMULE D INTEGRATION NUMERIQUE
C                           EXACTE POUR LES POLYNOMES Q3
C                           DERIVEES DES POLYNOMES AUX POINTS D
C                           INTEGRATION DES 4 COTES
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
      CALL SUPOBN(M,M,'2Q13',NFPOBA,LPAGE,NOPAG,
     &            2,1,1,1,0,
     &            1,4,4,POQUQ3,COQUQ3,QUQ1,DPXYZ,
     &            POLYPI,DPOLYP,D2POLY)
C
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     QUADRANGLE Q1 LAGRANGE : LES POLYNOMES ET LEURS DERIVEES
C     ----------------------  SONT CALCULES AUX 9 POINTS DE LA
C                             FORMULE D INTEGRATION NUMERIQUE DE
C                             GAUSS EXACTE POUR LES POLYNOMES Q3
C
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
      CALL SUPOBN(M,M,'2Q23',NFPOBA,LPAGE,NOPAG,
     &            2,1,1,1,0,
     &            1,4,9,POQUQ5,COQUQ5,QUQ1,DPXYZ,
     &            POLYPI,DPOLYP,D2POLY)
C
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     QUADRANGLE Q2 LAGRANGE LES POLYNOMES ET LEURS DERIVEES
C     --------------------- SONT CALCULES AUX 9 POINTS D UNE
C                           FORMULE D INTEGRATION NUMERIQUE
C                           EXACTE POUR LES POLYNOMES Q5
C                           DERIVEES DES POLYNOMES AUX POINTS D
C                           INTEGRATION DES 4 COTES
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
c     Q'2
      CALL SUPOBN(M,M,'2Q25',NFPOBA,LPAGE,NOPAG,
     &            2,1,1,1,0,
     &            2,8,9,POQUQ5,COQUQ5,QUQ2,DPXYZ,
     &            POLYPI,DPOLYP,D2POLY)
c     Q2 complet
      CALL SUPOBN(M,M,'2QC5',NFPOBA,LPAGE,NOPAG,
     &            2,1,1,1,0,
     &            2,9,9,POQUQ5,COQUQ5,QCQ2,DPXYZ,
     &            POLYPI,DPOLYP,D2POLY)
C
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++--
C           ELEMENT : TETRAEDRE P1-LAGRANGE
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     -------   ADRESSAGE   ------
      NBVAR = 3
      NDE   = 2
      NBTAST = NBTAST + 1
      ITA(1,NBTAST) = ICHAR4('TEP1')
      LONG = 4+32*NBREMO
      ITA(3,NBTAST) = LONG
      CALL READRE(NTYD,'TEP1',IA,LONG,M,NRET)
      ITA(2,NBTAST) = IA
C     ------  REMPLISSAGE DU TABLEAU   ------
      M(IA    ) = NBVAR
      M(IA + 1) = NDE
      M(IA+2)   = 0
      NBPOLY    = 4
      M(IA+3)   = NBPOLY
      CALL LECTUT(NTYD,M(IA+4),LONG-4)
C
C      -------MISE SUR LE FICHIER--------
      ITA(4,NBTAST) = NOPAG + 1
      CALL ESTASF(M,ITA(2,NBTAST),ITA(3,NBTAST),-1,NFPOBA,LPAGE,NOPAG)
C     ------   IMPRESSIONS DE CONTROLE   ------
      IA1 = (IA+3)/NBREMO
      WRITE (IMPRIM,104) (ITA(I,NBTAST),I=1,4),M(IA),(M(IA+I),I=1,3),
     + (DM(IA1+I),I=1,32)
C     ------------------------------------------------------------------
      CALL SUPOBN(M,M,'3P13',NFPOBA,LPAGE,NOPAG,3,1,1,1,0,
     &             1,4,1,POTEP1,COTEP1,M(IA+4),DPXYZ,POLYPI,DPOLYP,
     &             D2POLY)
C     ------------------------------------------------------------------
C    POLYNOMES ET LEURS DERIVEES SONT CALCULEES AUX 15
C    POINTS D UNE FORMULE D INTEGRATION NUMERIQUE EXACTE
C    POUR LES POLYNOMES P5
C     ------------------------------------------------------------------
C
      CALL SUPOBN(M,M,'3P23',NFPOBA,LPAGE,NOPAG,3,1,1,1,0,
     +             1,4,15,POTEP5,COTEP5,M(IA+4),DPXYZ,
     +             POLYPI,DPOLYP,D2POLY)
C
C    ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C           ELEMENT : TETRAEDRE P2-LAGRANGE
C    ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     -------   ADRESSAGE   ------
      NBVAR = 3
      NDE   = 3
      NBTAST = NBTAST + 1
      ITA(1,NBTAST) = ICHAR4('TEP2')
      LONG = 4+270*NBREMO
      ITA(3,NBTAST) = LONG
      CALL READRE(NTYD,'TEP2',IA,LONG,M,NRET)
      ITA(2,NBTAST) = IA
C     ------  REMPLISSAGE DU TABLEAU   ------
      M(IA    ) = NBVAR
      M(IA + 1) = NDE
      M(IA+2)   = 0 
      NBPOLY    = 10
      M(IA+3)   = NBPOLY
      CALL LECTUT(NTYD,M(IA+4),LONG-4)
C
C      -------MISE SUR LE FICHIER--------
      ITA(4,NBTAST) = NOPAG + 1
      CALL ESTASF(M,ITA(2,NBTAST),ITA(3,NBTAST),-1,NFPOBA,LPAGE,NOPAG)
C     ------   IMPRESSIONS DE CONTROLE   ------
       IA1=(IA+3)/NBREMO
      WRITE (IMPRIM,104) (ITA(I,NBTAST),I=1,4),M(IA),(M(IA+I),I=1,3),
     + (DM(IA1+I),I=1,50)
C     ------------------------------------------------------------------
C   CALCUL DES VALEURS DES POLYNOMES ET DE SES DERIVEES AUX 15 POINTS
C    D INTEGRATION NUMERIQUE
C     ------------------------------------------------------------------
      CALL SUPOBN(M,M,'3P25',NFPOBA,LPAGE,NOPAG,3,1,1,1,1,
     +             2,10,15,POTEP5,COTEP5,M(IA+4),DPXYZ,
     +             POLYPI,DPOLYP,D2POLY)
      CALL DERFAC(M,M,'5F25',5,10,2,M(IA+4),DPXYZ,7,COTRP5,7,COTRP5,
     +            NFPOBA,LPAGE,NOPAG)
      CALL TUER(CHAR4(ITA(1,NBTAST)),M)
C    ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C          ELEMENT : HEXAEDRE Q1-LAGRANGE
C    ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     -------   ADRESSAGE   ------
      NBVAR= 3
      NDE = 2
      NBTAST = NBTAST + 1
      ITA(1,NBTAST) = ICHAR4('HEQ1')
      LONG=4+64*NBREMO
      ITA(3,NBTAST) = LONG
      CALL READRE(NTYD,'HEQ1',IA,LONG,M,NRET)
      ITA(2,NBTAST) = IA
C     ------  REMPLISSAGE DU TABLEAU   ------
      M(IA    ) = NBVAR
      M(IA + 1) = NDE
      M(IA+2)   = 1
      NBPOLY    = 8
      M(IA+3)   = NBPOLY
C
      CALL LECTUT(NTYD,M(IA+4),LONG-4)
C
C      -------MISE SUR LE FICHIER--------
      ITA(4,NBTAST) = NOPAG + 1
      CALL ESTASF(M,ITA(2,NBTAST),ITA(3,NBTAST),-1,NFPOBA,LPAGE,NOPAG)
C     ------   IMPRESSIONS DE CONTROLE   ------
      IA1=(IA+3)/NBREMO
      WRITE (IMPRIM,104) (ITA(I,NBTAST),I=1,4),(M(IA+I-1),I=1,4),
     & (DM(IA1+I),I=1,50)
C     ------------------------------------------------------------------
C    POLYNOMES ET LEURS DERIVEES SONT CALCULEES AUX 8 SOMMETS
C    POINTS D UNE FORMULE D INTEGRATION NUMERIQUE EXACTE
C    POUR LES POLYNOMES Q1
C    DERIVEES DES POLYNOMES AUX POINTS D INTEGRATION DES FACES
C    DEGRE 3
C     ------------------------------------------------------------------
      CALL SUPOBN(M,M,'3Q13',NFPOBA,LPAGE,NOPAG,3,1,1,1,1,
     &             1,8,8,POHEQ3,COHEQ3,M(IA+4),DPXYZ,POLYPI,DPOLYP,
     &             D2POLY)
C     ------------------------------------------------------------------
C
C    POLYNOMES ET LEURS DERIVEES SONT CALCULEES AUX 8 SOMMETS
C    POINTS D UNE FORMULE D INTEGRATION NUMERIQUE EXACTE
C    POUR LES POLYNOMES Q3
C    DERIVEES DES POLYNOMES AUX POINTS D INTEGRATION DES FACES
C    DEGRE 5
C     ------------------------------------------------------------------
      CALL SUPOBN(M,M,'3Q23',NFPOBA,LPAGE,NOPAG,3,1,1,1,1,
     &             1,8,27,POHEQ5,COHEQ5,M(IA+4),DPXYZ,POLYPI,DPOLYP,
     &             D2POLY)
C
C    ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     HEXAEDRE  Q2-LAGRANGE   LES POLYNOMES ET LEURS DERIVEES
C     ----------------------  SONT CALCULES AUX 27 POINTS D UNE
C                             FORMULE D INTEGRATION NUMERIQUE
C                             EXACTE POUR LES POLYNOMES Q5
C                             DERIVEES DES POLYNOMES AUX POINTS
C                             D INTEGRATION DES FACES
C    ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C     ADRESSAGE DU TABLEAU 'HEQ2' DANS LE SUPER-TABLEAU M
C      NHEQ2  = ICHAR4( 'HEQ2' )
      NBTAST = NBTAST + 1
      ITA(1,NBTAST) = ICHAR4('HEQ2')
      LHEQ2  = 4+729*NBREMO
      ITA(3,NBTAST) = LHEQ2
      CALL READRE(NTYD,'HEQ2',IAHEQ2,LHEQ2,M,NRET)
      ITA(2,NBTAST) = IAHEQ2
C
C     LECTURE DES 27 MONOMES DES 27 POLYNOMES DE L HEXAEDRE UNITE Q2
C
C     ATTENTION : IL S AGIT ICI DE L INTERPOLATION Q2 COMPLETE
C     ----------- ELLE EST ENSUITE REDUITE PAR COMBINAISONS LINEAIRES
C                 C-A-D PAR SUPPRESSION DES POINTS BARYCENTRE DES CARRES
C
      M(IAHEQ2  ) = 3
      M(IAHEQ2+1) = 3
      M(IAHEQ2+2) = 1
      M(IAHEQ2+3) = 27
      CALL LECTUT(NTYD,M(IAHEQ2+4),LHEQ2-4)
c ------------------------------
c
c     pour complet!
c
      CALL READRE(NTYD,'HEQC',IAHEQC,LHEQ2,M,NRET)
      call trtata(m(iaheq2),m(iaheqc),LHEQ2)
c -------------------------------
C
C
C     SUPPRESSION DU BARYCENTRE DES 6 FACES CARRE PAR COMBINAISON
C     LINEAIRE DES POLYNOMES
C
      CALL CL3Q2C(M(IAHEQ2+4))
C
C      -------MISE SUR LE FICHIER--------
      ITA(4,NBTAST) = NOPAG + 1
      CALL ESTASF(M,ITA(2,NBTAST),ITA(3,NBTAST),-1,NFPOBA,LPAGE,NOPAG)
C
C
C     L IMPRESSION SUR LE LISTING DE SES CARACTERISTIQUES ET VALEURS
C
      IA1           = (IAHEQ2 + 3) / NBREMO
      L             = 20 * 27
      WRITE (IMPRIM,104) (ITA(I,NBTAST),I=1,4),(M(IAHEQ2-1+I),I=1,4),
     &            (DM(IA1+I),I=1,L)
C     ------------------------------------------------------------------
C      CALCUL DES VALEURS DES POLYNOMES ET DE SES DERIVEES
C      AUX 27 POINTS D INTEGRATION NUMERIQUE Q2 complet
C     ------------------------------------------------------------------
      CALL SUPOBN(M,M,'3QC5',NFPOBA,LPAGE,NOPAG,
     &            3,1,1,1,1,
     &            2,27,27,POHEQ5,COHEQ5,M(IAHEQC+4),DPXYZ,
     &            POLYPI,DPOLYP,D2POLY)
C     ------------------------------------------------------------------
C      CALCUL DES VALEURS DES POLYNOMES ET DE SES DERIVEES
C      AUX 27 POINTS D INTEGRATION NUMERIQUE Q'2 incomplet
C     ------------------------------------------------------------------
      CALL SUPOBN(M,M,'3Q25',NFPOBA,LPAGE,NOPAG,
     &            3,1,1,1,1,
     &            2,20,27,POHEQ5,COHEQ5,M(IAHEQ2+4),DPXYZ,
     &            POLYPI,DPOLYP,D2POLY)
C
      CALL DERFAC(M,M,'7F25',7,20,2,M(IAHEQ2+4),DPXYZ,9,COQUQ5,9,COQUQ5,
     &            NFPOBA,LPAGE,NOPAG)
C
      CALL TUER(CHAR4(ITA(1,NBTAST)),M)
C
C    ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PENTAEDRE  R1-LAGRANGE  LES POLYNOMES ET LEURS DERIVEES
C     ----------------------  SONT CALCULES AUX  6 POINTS D UNE
C                             FORMULE D INTEGRATION NUMERIQUE
C                             EXACTE POUR LES POLYNOMES R1
C                             DERIVEES DES POLYNOMES AUX 4 SOMMETS DES
C                             5 FACES
C    ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     -------   ADRESSAGE   ------
      NBVAR = 3
      NDE   = 2
      NBTAST = NBTAST + 1
      ITA(1,NBTAST) = ICHAR4('PER1')
      LONG=4+48*NBREMO
      ITA(3,NBTAST) = LONG
      CALL READRE(NTYD,'PER1',IA,LONG,M,NRET)
      ITA(2,NBTAST) = IA
C     ------  REMPLISSAGE DU TABLEAU   ------
      M(IA    ) = NBVAR
      M(IA + 1) = NDE
      M(IA+2)   = 2
      NBPOLY    = 6 
      M(IA+3)   = NBPOLY
C
      CALL LECTUT(NTYD,M(IA+4),LONG-4)
C
C      -------MISE SUR LE FICHIER--------
      ITA(4,NBTAST) = NOPAG + 1
      CALL ESTASF(M,ITA(2,NBTAST),ITA(3,NBTAST),-1,NFPOBA,LPAGE,NOPAG)
C     ------   IMPRESSIONS DE CONTROLE   ------
      IA1=(IA+3)/NBREMO
      WRITE (IMPRIM,104) (ITA(I,NBTAST),I=1,4),(M(IA+I-1),I=1,4),
     & (DM(IA1+I),I=1,48)
C
      CALL SUPOBN(M,M,'3R13',NFPOBA,LPAGE,NOPAG,3,1,1,1,0,
     &             1,6,6,POPER2,COPER2,M(IA+4),DPXYZ,POLYPI,DPOLYP,
     &             D2POLY)
C
      CALL SUPOBN(M,M,'3R23',NFPOBA,LPAGE,NOPAG,3,1,1,1,0,
     &             1,6,21,POPER5,COPER5,M(IA+4),DPXYZ,
     &             POLYPI,DPOLYP,D2POLY)
C
C    ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C          ELEMENT : PENTAEDRE R2-LAGRANGE
C                    THERMIQUE  ( SIMPLE PRECISION )
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     -------   ADRESSAGE   ------
      NBVAR = 3
      NDE   = 3
      NBTAST = NBTAST + 1
      ITA(1,NBTAST) = ICHAR4('PER2')
      LONG = 4+486*NBREMO
      ITA(3,NBTAST) = LONG
      CALL READRE(NTYD,'PER2',IA,LONG,M,NRET)
      ITA(2,NBTAST) = IA
C     ------  REMPLISSAGE DU TABLEAU   ------
      M(IA    ) = NBVAR
      M(IA + 1) = NDE
      M(IA+2)   = 2
      NBPOLY    = 18
      M(IA+3)   = NBPOLY
C
      CALL LECTUT(NTYD,M(IA+4),LONG-4)
C SUPPRESSION DU BARYCENTRE DES 3 FACES CARRE PAR COMBINAISON
C   LINEAIRE DES POLYNOMES
      CALL CL3R2C(M(IA+4))
C NOMBRE DE POLYNOME
      NBPOLY = 15
      M(IA+3) = NBPOLY
      ITA(3,NBTAST) = LONG-162
C
C      -------MISE SUR LE FICHIER--------
      ITA(4,NBTAST) = NOPAG + 1
      CALL ESTASF(M,ITA(2,NBTAST),ITA(3,NBTAST),-1,NFPOBA,LPAGE,NOPAG)
C     ------   IMPRESSIONS DE CONTROLE   ------
        IA1=(IA+3)/NBREMO
      WRITE (IMPRIM,104) (ITA(I,NBTAST),I=1,4),(M(IA+I-1),I=1,4),
     & (DM(IA1+I),I=1,50)
C     ------------------------------------------------------------------
C    POLYNOMES ET LEURS DERIVEES SONT CALCULEES AUX 6 POINTS D UNE
C    FORMULE D INTEGRATION NUMERIQUE EXACTE POUR LES POLYNOMES R1
C    DERIVEES DES POLYNOMES AUX 4 SOMMETS DES 5 FACES
C     ------------------------------------------------------------------
      CALL SUPOBN(M,M,'3R25',NFPOBA,LPAGE,NOPAG,3,1,1,1,1,
     &             2,15,21,POPER5,COPER5,M(IA+4),DPXYZ,POLYPI,DPOLYP,
     &             D2POLY)
C
      CALL DERFAC(M,M,'6F25',6,15,2,M(IA+4),DPXYZ,7,COTRP5,9,COQUQ5,
     &            NFPOBA,LPAGE,NOPAG)
C====================================================================
C  TABLEAUX POUR CERTAINS ELEMENTS DE THERMIQUE EN SIMPLE PRECISION
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  +          ELEMENTS HEXA3Q2D ET HEXA3Q2C THERMIQUES               +
C  +          TOUS LES TABLEAUX SONT EN SIMPLE PRECISION             +
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      NUTA1 = NBTAST+1
C     NUTA1 EST LE NUMERO DU PREMIER TABLEAU ASSOCIE DE L ELEMENT
C     TABLEAU '3T2I'
C     --------------
C     IP   : PERMUTATION DE COMPOSANTE PAR COMPOSANTE A NOEUD PAR NOEUD
C     NPI  : NOMBRE DE POINTS D INTEGRATION SUR LE CUBE
C     NPIS : NOMBRE DE POINTS D INTEGRATION SUR LE CARRE
C     POID :  LES NPI POIDS DE LA FORMULE D INTEGRATION NUMERIQUE
C     POISMS : LES NPIS POIDS SUR LE CARRE ,EN DOUBLE PRECISION
C  ...................................................................
      NPI  = 27
      NPIS =  9
      NT=NBTAST +1
      NBTAST = NBTAST + 1
      ITA(1,NBTAST) = ICHAR4('3T2I')
      ITA(3,NBTAST) = 2+NPI+NPIS
      CALL READRE(NTYR,'3T2I',ITA(2,NBTAST),ITA(3,NBTAST),M,NRET)
      ITA1 = ITA(2,NBTAST)
      CALL LECTUT(1,M(ITA1),2)
      LGTAB=NPI+NPIS
      ITA1 = ITA1 + 2
      CALL LECTUT(NTYR,M(ITA1),LGTAB)
C
C     TABLEAU '3T2P'
C     --------------
C     COEFFICIENTS DES 20 POLYNOMES DE BASE DE L HEXAEDRE Q2'
      NBTAST = NBTAST + 1
      ITA(1,NBTAST) = ICHAR4('3T2P')
      ITA(3,NBTAST) = 540
      CALL READRE(NTYR,'3T2P',ITA(2,NBTAST),ITA(3,NBTAST),M,NRET)
      ITA1 = ITA(2,NBTAST)
      CALL LECTUT(2,M(ITA1),540)
C
C     TABLEAU '3T1P'
C     --------------
C     COEFFICIENTS DES 8 POLYNOMES DE BASE DE L HEXAEDRE Q1'
      NBTAST = NBTAST + 1
      ITA(1,NBTAST) = ICHAR4('3T1P')
      ITA(3,NBTAST) = 64
      CALL READRE(NTYR,'3T1P',ITA(2,NBTAST),ITA(3,NBTAST),M,NRET)
      ITA1 = ITA(2,NBTAST)
      CALL LECTUT(2,M(ITA1),64)
C
C     TABLEAU '3T2Q'
C     --------------
C     COEFFICIENTS DES DERIVEES DES 20 POLYNOMES DE BASE DE L HEXAEDRE Q
      NBTAST = NBTAST + 1
      ITA(1,NBTAST) = ICHAR4('3T2Q')
      ITA(3,NBTAST) = 1620
      CALL READRE(NTYR,'3T2Q',ITA(2,NBTAST),ITA(3,NBTAST),M,NRET)
C
C     TABLEAU '3T2V'
C     --------------
C     VALEURS DES 20 POLYNOMES DE BASE DE L HEXAEDRE Q2'
C     AUX NPI POINTS D INTEGRATION NUMERIQUE
      NBTAST = NBTAST + 1
      ITA(1,NBTAST) = ICHAR4('3T2V')
      ITA(3,NBTAST) = 20*NPI
      CALL READRE(NTYR,'3T2V',ITA(2,NBTAST),ITA(3,NBTAST),M,NRET)
C
C     TABLEAU '3T2D'
C     --------------
C     VALEURS DES DERIVEES DES 20 POLYNOMES DE BASE DE L HEXAEDRE Q2'
      NBTAST = NBTAST + 1
      ITA(1,NBTAST) = ICHAR4('3T2D')
      ITA(3,NBTAST) = 60*NPI
      CALL READRE(NTYR,'3T2D',ITA(2,NBTAST),ITA(3,NBTAST),M,NRET)
C
C     TABLEAU '2T2V'
C     --------------
C     VALEURS DES 8 POLYNOMES DE BASE DU QUADRANGLE Q2'
C     AUX NPIS POINTS D INTEGRATION NUMERIQUE
      NBTAST = NBTAST + 1
      ITA(1,NBTAST) = ICHAR4('2T2V')
      ITA(3,NBTAST) = 8*NPIS
      CALL READRE(NTYR,'2T2V',ITA(2,NBTAST),ITA(3,NBTAST),M,NRET)
C
C     TABLEAU '2T2D'
C     --------------
C     VALEURS DES DERIVEES DES 8 POLYNOMES DE BASE DU QUADRANGLE Q2'
C     AUX NPIS POINTS D INTEGRATION NUMERIQUE
      NBTAST = NBTAST + 1
      ITA(1,NBTAST) = ICHAR4('2T2D')
      ITA(3,NBTAST) = 16*NPIS
      CALL READRE(NTYR,'2T2D',ITA(2,NBTAST),ITA(3,NBTAST),M,NRET)
C
C     TABLEAU 'T2Q2'
C     --------------
C     VALEURS DES PI * PJ POLYNOMES DE BASE DE L HEXAEDRE Q2'
C     AUX NPI POINTS D INTEGRATION NUMERIQUE
      NBTAST = NBTAST + 1
      ITA(1,NBTAST) = ICHAR4('T2Q2')
      ITA(3,NBTAST) = 210*NPI
      CALL READRE(NTYR,'T2Q2',ITA(2,NBTAST),ITA(3,NBTAST),M,NRET)
C
C     TABLEAU '3T1D'
C     --------------
C     VALEURS DES DERIVEES DES 8 POLYNOMES DE L HEXAEDRE Q1
C     AUX NPI POINTS D INTEGRATION NUMERIQUE
      NBTAST = NBTAST + 1
      ITA(1,NBTAST) = ICHAR4('3T1D')
      ITA(3,NBTAST) = 24*NPI
      CALL READRE(NTYR,'3T1D',ITA(2,NBTAST),ITA(3,NBTAST),M,NRET)
C
C     TABLEAU '2T1D'
C     --------------
C     VALEURS DES DERIVEES DES 4 POLYNOMES DE BASE DU QUADRANGLE Q1
C     AUX NPIS POINTS D INTEGRATION NUMERIQUE
      NBTAST = NBTAST + 1
      ITA(1,NBTAST) = ICHAR4('2T1D')
      ITA(3,NBTAST) = 8*NPIS
      CALL READRE(NTYR,'2T1D',ITA(2,NBTAST),ITA(3,NBTAST),M,NRET)
C
C     TABLEAU '3T1Q'
C     --------------
C     COEFFICIENTS DES DERIVEES DES 8 POLYNOMES DE BASE DE L HEXAEDRE Q1
      NBTAST = NBTAST + 1
      ITA(1,NBTAST) = ICHAR4('3T1Q')
      ITA(3,NBTAST) = 192
      CALL READRE(NTYR,'3T1Q',ITA(2,NBTAST),ITA(3,NBTAST),M,NRET)
C
C     TABLEAU '3T2F'
C     --------------
C     COEFFICIENTS DES POLYNOMES DE BASE DE Q2(R3) AUX POINTS
C     D INTEGRATION SUR LES FACES DE L HEXAEDRE
      NBTAST = NBTAST + 1
      ITA(1,NBTAST) = ICHAR4('3T2F')
      ITA(3,NBTAST) = 120*NPIS
      CALL READRE(NTYR,'3T2F',ITA(2,NBTAST),ITA(3,NBTAST),M,NRET)
C
C     TABLEAU '3T1F'
C     --------------
C     COEFFICIENTS DES POLYNOMES DE BASE DE Q1(R3) AUX POINTS
C     D INTEGRATION SUR LES FACES DE L HEXAEDRE
      NBTAST = NBTAST + 1
      ITA(1,NBTAST) = ICHAR4('3T1F')
      ITA(3,NBTAST) = 48*NPIS
      CALL READRE(NTYR,'3T1F',ITA(2,NBTAST),ITA(3,NBTAST),M,NRET)
C     ------   CALCUL DE CES  TABLEAUX   ------
      ITA1 = ITA(2,NT)
      NPI  = M(ITA1)
      NPIS = M(ITA1+1)
      ITA1 = ITA1+2
      ITA2 = ITA1+NPI
      CALL TA3Q2S(M(ITA(2,NT+1)),M(ITA(2,NT+2)),M(ITA(2,NT+3)),
     +            M(ITA(2,NT+4)),M(ITA(2,NT+5)),M(ITA(2,NT+6)),
     +            M(ITA(2,NT+7)),M(ITA(2,NT+8)),M(ITA(2,NT+9)),
     +            M(ITA(2,NT+10)),M(ITA(2,NT+11)),
     +            M(ITA(2,NT+12)),M(ITA(2,NT+13)),
     +            NPI,NPIS,M(ITA1),M(ITA2))
C     ---   SAUVEGARDE SUR LE FICHIER NFPOBA DE CES  TABLEAUX   ---
      DO 3 I=NT,NBTAST
         ITA(4,I) = NOPAG+1
         CALL ESTASF(M,ITA(2,I),ITA(3,I),-1,NFPOBA,LPAGE,NOPAG)
C        ---   IMPRESSION DU TABLEAU   ---
C         L  = ITA(3,I)
         IA = ITA(2,I)
         IF( I.EQ.NUTA1) THEN
            WRITE (IMPRIM,101) (ITA(J,I),J=1,4),M(IA),M(IA+1),
     +                         (XM(IA+J+1),J=1,36)
         ELSE
            WRITE (IMPRIM,100) (ITA(J,I),J=1,4),(XM(IA+J-1),J=1,50)
         END IF
         CALL TUER(CHAR4(ITA(1,I)),M)
    3 CONTINUE
C
C++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C ELEMENT DE COQ
C___________________________________________________________
C     TABLEAU '3COQ'
C     --------------
       NBTAST=NBTAST+1
       ITA(1,NBTAST) = ICHAR4('3COQ')
       ITA(3,NBTAST) = 729*NBREMO
       CALL READRE(NTYD,'3COQ',ITA(2,NBTAST),ITA(3,NBTAST),M,NRET)
       CALL TA3COQ(M(ITA(2,NBTAST)))
       ITA(4,NBTAST)=NOPAG+1
       CALL ESTASF(M,ITA(2,NBTAST),ITA(3,NBTAST),-1,NFPOBA,LPAGE,NOPAG)
       IA=(ITA(2,NBTAST)-1)/NBREMO
       WRITE (IMPRIM,100) (ITA(J,NBTAST),J=1,4),(DM(IA+J),J=1,50)
       CALL TUER(CHAR4(ITA(1,NBTAST)),M)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     TABLEAU POUR 2P3D
C     -----------------
C  ...................................................................
      NBPOLY = 9
      NPI    = 7
      NBTAST = NBTAST+1
      ITA(1,NBTAST)=ICHAR4('2P3D')
      L = 2 + 378*NBREMO
      ITA(3,NBTAST)=L
      CALL READRE(NTYD,'2P3D',IA,L,M,NRET)
      ITA(2,NBTAST)=IA
      M(IA)=NBPOLY
      M(IA+1)=NPI
C      L=L/2-1
      IA1=(IA+1)/NBREMO
      IAP3D=IA1+1
      CALL TA2P3D(DM(IAP3D))
      ITA(4,NBTAST)=NOPAG+1
      CALL ESTASF(M,ITA(2,NBTAST),ITA(3,NBTAST),-1,NFPOBA,LPAGE,NOPAG)
      WRITE (IMPRIM,101) (ITA(I,NBTAST),I=1,4),M(IA),M(IA+1),(DM(IA1+I),
     +   I=1,50)
      CALL TUER(CHAR4(ITA(1,NBTAST)),M)
C
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   ELEMENTS 2Q2 SERENDIP ELASTIQUES
C   TOUS LES TABLEAUX SONT EN DOUBLE PRECISION
C  ...................................................................
      NUTA1  = NBTAST + 1
C
C  TABLEAU POIB : POIDS DES POINTS D INTEGRATION POUR UNE ARETE
C  ------------
      NBTAST=NBTAST+1
      ITA(1,NBTAST)=ICHAR4('POIB')
      ITA(3,NBTAST)= 5 * NBREMO
      CALL READRE(NTYD,'POIB',ITA(2,NBTAST),ITA(3,NBTAST),M,NRET)
C
C  TABLEAU POIS : POIDS DES POINTS D INTEGRATION POUR UN QUADRANGLE
C  ------------
      NBTAST=NBTAST+1
      ITA(1,NBTAST)=ICHAR4('POIS')
      ITA(3,NBTAST)=13*NBREMO
      CALL READRE(NTYD,'POIS',ITA(2,NBTAST),ITA(3,NBTAST),M,NRET)
C
C TABLEAU PP2S
C -------------
C VALEURS DES PI*PJ POLYNOMES DE BASE AUX POINTS D INTEGRATION NUMERIQUE
      NBTAST=NBTAST+1
      ITA(1,NBTAST)=ICHAR4('PP2S')
      ITA(3,NBTAST)= 468*NBREMO
      CALL READRE(NTYD,'PP2S',ITA(2,NBTAST),ITA(3,NBTAST),M,NRET)
C
C TABLEAU VP2S
C ------------
C VALEURS DES 8 POLYNOMES DE BASE AUX POINTS D INTEGRATION NUMERIQUE
      NBTAST=NBTAST+1
      ITA(1,NBTAST)=ICHAR4('VP2S')
      ITA(3,NBTAST)=104*NBREMO
      CALL READRE(NTYD,'VP2S',ITA(2,NBTAST),ITA(3,NBTAST),M,NRET)
C
C TABLEAU DP2S
C ------------
C VALEURS DES DERIVEES DES 8 POLYNOMES DE BASE AUX POINTS D INTEGRATION
      NBTAST=NBTAST+1
      ITA(1,NBTAST)=ICHAR4('DP2S')
      ITA(3,NBTAST)=208*NBREMO
      CALL READRE(NTYD,'DP2S',ITA(2,NBTAST),ITA(3,NBTAST),M,NRET)
C
C TABLEAU PB2S
C ------------
C VALEURS DES 3 POLYNOMES DE BASE SUR UNE ARETE AUX POINTS D INTEGRATION
      NBTAST=NBTAST+1
      ITA(1,NBTAST)=ICHAR4('PB2S')
      ITA(3,NBTAST)= 15*NBREMO
      CALL READRE(NTYD,'PB2S',ITA(2,NBTAST),ITA(3,NBTAST),M,NRET)
C
C TABLEAU DB2S
C ------------
C VALEURS DES DERIVEES DES 3 POLYNOMES DE BASE SUR UNE ARETE AUX POINTS
C D INTEGRATION NUMERIQUE
      NBTAST=NBTAST+1
      ITA(1,NBTAST)=ICHAR4('DB2S')
      ITA(3,NBTAST)= 15*NBREMO
      CALL READRE(NTYD,'DB2S',ITA(2,NBTAST),ITA(3,NBTAST),M,NRET)
C
C TABLEAU DPQ1
C ------------
C VALEURS DES DERIVEES DES 4 POLYNOMES Q1 AUX POINTS D INTEGRATION
      NBTAST=NBTAST+1
      ITA(1,NBTAST)=ICHAR4('DPQ1')
      ITA(3,NBTAST)= 104*NBREMO
      CALL READRE(NTYD,'DPQ1',ITA(2,NBTAST),ITA(3,NBTAST),M,NRET)
C     ---   CALCUL DES TABLEAUX   ---
      CALL TA2Q2S(M(ITA(2,NUTA1)),M(ITA(2,NUTA1+1)),M(ITA(2,NUTA1+2)),
     +            M(ITA(2,NUTA1+3)),M(ITA(2,NUTA1+4)),M(ITA(2,NUTA1+5)),
     +            M(ITA(2,NUTA1+6)),M(ITA(2,NUTA1+7)))
C     ------  SAUVEGARDE SUR LE FICHIER NFPOBA  ------
      DO 5 I=NUTA1,NBTAST
         ITA(4,I)=NOPAG+1
         CALL ESTASF(M,ITA(2,I),ITA(3,I),-1,NFPOBA,LPAGE,NOPAG)
         CALL TUER(CHAR4(ITA(1,I)),M)
    5 CONTINUE
C
C    ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C          ELEMENT : QUADRANGLE LAGRANGE DEGRE 2
C                    THERMIQUE  ( SIMPLE PRECISION )
C    ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C        ON STOCKE  SUCCESSIVEMENT :
C           NBPOLY  : NOMBRE DE POLYNOMES DE BASE  ( 9 )
C           NPI     : NOMBRE DE POINTS D INTEGRATION ( 9 ) ( SURFACE)
C           POIDS   : LES NPI POIDS DE LA FORMULE DE GAUSS
C           POL     : POL(I,K)   : I=1,NBPOLY  ET K=1,NPI
C                    VALEURS DES NBPOLY POLYNOMES DE BASE AUX NPI POINTS
C           DP      : DP(J,I,K)  : J=1,2  I ET K COMME CI-DESSUS
C                    VALEURS DES DERIVES DES NBPOLY POLYNOMES DE BASE
C                    AUX NPI POINTS
C                    I = 1 ==- DP./ DX        I = 2 ==- DP./ DY
C  ...................................................................
      NBPOLY = 9
      NPI    = 9
      NBTAST = NBTAST + 1
      ITA(1,NBTAST) = ICHAR4('2T30')
      LONG   = 2 + NPI * ( 1 + 3 * NBPOLY )
C      LON1   = LONG - 1
      ITA(3,NBTAST) = LONG
      CALL READRE(NTYR,'2T30',IA,LONG,M,NRET)
      ITA(2,NBTAST) = IA
C     ------  REMPLISSAGE DU TABLEAU   ------
      M(IA    ) = NBPOLY
      M(IA + 1) = NPI
      IAPOID = IA + 2
      IAPOL  = IAPOID +  NPI
      IADPOL = IAPOL  +  NPI * NBPOLY
      CALL VAR2Q4(NBPOLY,NPI,M(IAPOID),M(IAPOL),M(IADPOL))
C     ------   MISE SUR FICHIER   ------
      ITA(4,NBTAST) = NOPAG + 1
      CALL ESTASF(M,ITA(2,NBTAST),ITA(3,NBTAST),-1,NFPOBA,LPAGE,NOPAG)
C     ------   IMPRESSIONS DE CONTROLE   ------
      WRITE (IMPRIM,101) (ITA(I,NBTAST),I=1,4),M(IA),M(IA+1),(XM(IA+I),
     +   I=2,50)
      CALL TUER(CHAR4(ITA(1,NBTAST)),M)
C    ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C          ELEMENT : QUADRANGLE LAGRANGE DEGRE 2 ( PRIME ) COURBE
C                    THERMIQUE  ( SIMPLE PRECISION )
C    ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C        ON STOCKE  SUCCESSIVEMENT :
C           NBPOLY  : NOMBRE DE POLYNOMES DE BASE  ( 8 )
C           NPI     : NOMBRE DE POINTS D INTEGRATION ( 9 ) ( SURFACE)
C           POIDS   : LES NPI POIDS DE LA FORMULE DE GAUSS
C           POL     : POL(I,K)   : I=1,NBPOLY  ET K=1,NPI
C                    VALEURS DES NBPOLY POLYNOMES DE BASE AUX NPI POINTS
C           DP      : DP(J,I,K)  : J=1,2  I ET K COMME CI-DESSUS
C                    VALEURS DES DERIVES DES NBPOLY POLYNOMES DE BASE
C                    AUX NPI POINTS
C                    I = 1 ==- DP./ DX        I = 2 ==- DP./ DY
C  ....................................................................
      NBPOLY = 8
      NPI    = 9
      NBTAST = NBTAST + 1
      ITA(1,NBTAST) = ICHAR4('2T25')
      LONG   = 2 + NPI * ( 1 + 3 * NBPOLY )
C      LON1   = LONG - 1
      ITA(3,NBTAST) = LONG
      IA     = 0
      CALL READRE(NTYR,'2T25',IA,LONG,M,NRET)
      ITA(2,NBTAST) = IA
C     ------  REMPLISSAGE DU TABLEAU   ------
      M(IA    ) = NBPOLY
      M(IA + 1) = NPI
      IAPOID = IA + 2
      IAPOL  = IAPOID +  NPI
      IADPOL = IAPOL  +  NPI * NBPOLY
      CALL VAR2Q5(NBPOLY,NPI,M(IAPOID),M(IAPOL),M(IADPOL))
C     ------   MISE SUR FICHIER   ------
      ITA(4,NBTAST) = NOPAG + 1
      CALL ESTASF(M,ITA(2,NBTAST),ITA(3,NBTAST),-1,NFPOBA,LPAGE,NOPAG)
C     ------   IMPRESSIONS DE CONTROLE   ------
      WRITE (IMPRIM,101) (ITA(I,NBTAST),I=1,4),M(IA),M(IA+1),(XM(IA+I),
     +   I=2,50)
      CALL TUER(CHAR4(ITA(1,NBTAST)),M)
C C EST EN DOUBLE AVEC  3Q13 ET 2Q13 MAIS l ORDRE DES POLYNOMES
C EST DIFFERENT POUR UNE RAISON NON EXPLICITEE
C    ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C          ELEMENT : HEXAEDRE LAGRANGE DEGRE 1 DROIT ( ELASTIQUE )
C                    INTEGRATION AUX POINTS DE GAUSS
C    ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C        ON STOCKE  SUCCESSIVEMENT :
C           POIDS   : LES NPI POIDS DE LA FORMULE DE GAUSS ( VOLUME )
C           POIDSS  : LES NPIS POIDS DE LA FORMULE DE GAUSS ( SURFACE )
C           POL     : POL(I,K)   : I=1,NBPOLY  ET K=1,NPI
C                    VALEURS DES NBPOLY POLYNOMES DE BASE AUX NPI POINTS
C           POLS    : POLS(I,K)   : I=1,NBPOLS  ET K=1,NPIS
C                    VALEURS DES DERIVES DES NBPOLY POLYNOMES DE BASE
C                    AUX NPI POINTS
C           DPOL    : DPOL(J,I,K) : J=1,3  I ET K COMME CI-DESSUS
C                    I = 1 ==> DP./ DX        I = 2 ==> DP./ DY
C           DPOLS   : DPOLS(J,I,K) : J=1,2  I ET K COMME CI-DESSUS
C  ...................................................................
      NTY   = IINFO('REEL2')
      CALL TYPMOT(NTY,NBREMO)
      NBPOLY = 8
      NPI    = 8
      NBPOLS = 4
      NPIS   = 4
      NBTAST = NBTAST + 1
      ITA(1,NBTAST) = ICHAR4('3Q1G')
      LONG   = NBREMO * (NPI * (1 + 4*NBPOLY) + NPIS * (1 + 3*NBPOLS))
      ITA(3,NBTAST) = LONG
      CALL READRE(NTY,'3Q1G',IA,LONG,M,NRET)
      ITA(2,NBTAST) = IA
C     ------  REMPLISSAGE DU TABLEAU   ------
      IAPOID = IA
      IAPOIS = IAPOID + NBREMO * NPI
      IAPOL  = IAPOIS + NBREMO * NPIS
      IAPOS  = IAPOL  + NBREMO * NPI * NBPOLY
      IADPOL = IAPOS  + NBREMO * NPIS * NBPOLS
      IADPOS = IADPOL + NBREMO * 3 * NPI * NBPOLY
      CALL VAD3Q1(NBPOLY,NPI,NPIS,M(IAPOID),M(IAPOL),M(IADPOL),
     +            M(IAPOIS),M(IAPOS),M(IADPOS))
C     ------   MISE SUR FICHIER   ------
      ITA(4,NBTAST) = NOPAG + 1
      CALL ESTASF(M,ITA(2,NBTAST),ITA(3,NBTAST),-1,NFPOBA,LPAGE,NOPAG)
C     ------   IMPRESSIONS DE CONTROLE   ------
      IA1 = ( IA + 1 ) / NBREMO
      WRITE (IMPRIM,101) (ITA(I,NBTAST),I=1,4),NBPOLY,NPI,(DM(IA1+I),
     +   I=0,300)
      CALL TUER(CHAR4(ITA(1,NBTAST)),M)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C              INSERER ICI LES TABLEAUX DES NOUVEAUX ELEMENTS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
      NODEPA = NOPAG + 1
C      NUTA1  = NBTAST + 1
C     NUTA1 EST LE NUMERO DU PREMIER TABLEAU DU NOUVEL ELEMENT
C     MISE A ZERO DE L ADRESSE DANS M DES TABLEAUX
C     MISE A JOUR DE LA 1-ERE PAGE
C
      DO 4 I=1,NBTAST
         ITA(2,I) = 0
    4 CONTINUE
      CALL ECRDIR(-NFPOBA,1,NELFI)
C
C     FERMETURE DU FICHIER NFPOBA
C
      CALL FERDIR(-NFPOBA,M)
      WRITE (IMPRIM,900) NELFI
      END
