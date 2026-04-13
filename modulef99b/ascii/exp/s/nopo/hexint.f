      SUBROUTINE HEXINT(N1,N2,N3,XYZG,NUMERO,MAT,INDI,INDJ,INDK,IMPRE)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : CREATION DES POINTS INTERNES DANS UN HEXAEDRE
C     ---   ( METHODE A. MARROCCO )
C     ETAPE 1 : CHAPEAU    ==> REEL DROIT ( I.E. POLYNOMES Q1 )
C     ETAPE 2 : REEL DROIT ==> REEL       ( I.E. DEFORMATIONS )
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     IN :
C     --  N         : PARAMETRE DE DECOUPE
C         XYZG(3,*) : COORDONNEES ( TABLEAU GENERAL )
C         NUMERO    : NUMERO DU NOEUD A CREER
C         MAT       : MATRICE DE NUMEROTATION GLOBALE
C         INDI,J,K  : POSITION DU NOEUD A CREER
C     OUT :
C     ---
C         XYZG(3,*) : LES COORDONNEES FINALES ( COMPLEMENT )
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. G.  INRIA 1988
C     .................................................................
      INTEGER MAT(1:3,0:N1+1,0:N2+1,0:N3+1),BETA
      INTEGER INDIC(8)
      REAL    XYZG(3,*)
      REAL XYZHAT(3),XYZDRO(3),XYZREF(3),DEFO(3)
  110 FORMAT(' HEXINT : POINT INTERNE ',I6,' ( ',3I6,' ) : ',3G15.7)
C
      IMPRIM = IINFO('IMPRIMANTE')
      N1P1   = N1 + 1
      N2P1   = N2 + 1
      N3P1   = N3 + 1
C     STEP 1 --------------------------------------------------------
C     ------   POINT DE REFERENCE SUR L'HEXAEDRE UNITE         ------
C     ------   NUMEROS GLOBAUX DES 8 SOMMETS                   ------
C     ------   CALCUL DE L'IMAGE DE XYZHAT , LE POINT INDI,J,K ------
C     ---------------------------------------------------------------
      XYZHAT(1)  = INDI / FLOAT( N1P1 )
      XYZHAT(2)  = INDJ / FLOAT( N2P1 )
      XYZHAT(3)  = INDK / FLOAT( N3P1 )
      XH = XYZHAT(1)
      YH = XYZHAT(2)
      ZH = XYZHAT(3)
      INDIC(1) = MAT(1,0   ,0   ,0)
      INDIC(2) = MAT(1,N1P1,0   ,0)
      INDIC(3) = MAT(1,N1P1,N2P1,0)
      INDIC(4) = MAT(1,0   ,N2P1,0)
      INDIC(5) = MAT(1,0   ,0   ,N3P1)
      INDIC(6) = MAT(1,N1P1,0   ,N3P1)
      INDIC(7) = MAT(1,N1P1,N2P1,N3P1)
      INDIC(8)= MAT(1,0    ,N2P1,N3P1)
C     ------        TRANSFORMATION Q1 DE XYZHAT                ------
      CALL TRANQ1(XH,YH,ZH,INDIC,XYZG,XYZDRO)
C     STEP 2 --------------------------------------------------------
C     ------      CALCUL DES DEFORMATIONS                      ------
C     ---------------------------------------------------------------
      ALPHA = 0.
C     ------   BETA : PARAMETRE DE RAIDEUR ( ON DONNE SQRT(BETA) )
      BETA  = 2
      DO 1 I=1,3
         DEFO(I) = 0.
    1 CONTINUE
C     ---------------------------------------------
C     ------   CONTRIBUTIONS DES 8 SOMMETS   ------
C     ---------------------------------------------
C     --- S1 :
      NUM1 = MAT(1,0,0,0)
      NUM2 = MAT(1,1,0,0)
      DIST = 0.
      DO 11 I=1,3
         DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
   11 CONTINUE
      DIST1 = SQRT(DIST)
      DIST  = 0.
      NUM2 = MAT(1,0,1,0)
      DO 12 I=1,3
         DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
   12 CONTINUE
      DIST1 = DIST1 + SQRT(DIST)
      DIST  = 0.
      NUM2 = MAT(1,0,0,1)
      DO 13 I=1,3
         DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
   13 CONTINUE
      DIST1 = DIST1 + SQRT(DIST)
      OMEGK = DIST1 / 3.
      DIST  = 0.
      DO 14 I=1,3
         DIST = DIST +  ( XYZG(I,INDIC(1)) - XYZDRO(I) )**2
   14 CONTINUE
      ALPHK = 1. / ( DIST**BETA )
      ALPHA = ALPHA + OMEGK * ALPHK
C     --- S2 :
      NUM1 = MAT(1,N1P1,0,0)
      NUM2 = MAT(1,N1,0,0)
      DIST = 0.
      DO 21 I=1,3
         DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
   21 CONTINUE
      DIST1 = SQRT(DIST)
      DIST  = 0.
      NUM2 = MAT(1,N1P1,1,0)
      DO 22 I=1,3
         DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
   22 CONTINUE
      DIST1 = DIST1 + SQRT(DIST)
      DIST  = 0.
      NUM2 = MAT(1,N1P1,0,1)
      DO 23 I=1,3
         DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
   23 CONTINUE
      DIST1 = DIST1 + SQRT(DIST)
      OMEGK = DIST1 / 3.
      DIST  = 0.
      DO 24 I=1,3
         DIST = DIST +  ( XYZG(I,INDIC(2)) - XYZDRO(I) )**2
   24 CONTINUE
      ALPHK = 1. / ( DIST**BETA )
      ALPHA = ALPHA + OMEGK * ALPHK
C     --- S3 :
      NUM1 = MAT(1,N1P1,N2P1,0)
      NUM2 = MAT(1,N1P1,N2,0)
      DIST = 0.
      DO 31 I=1,3
         DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
   31 CONTINUE
      DIST1 = SQRT(DIST)
      DIST  = 0.
      NUM2 = MAT(1,N1,N2P1,0)
      DO 32 I=1,3
         DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
   32 CONTINUE
      DIST1 = DIST1 + SQRT(DIST)
      DIST  = 0.
      NUM2 = MAT(1,N1P1,N2P1,1)
      DO 33 I=1,3
         DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
   33 CONTINUE
      DIST1 = DIST1 + SQRT(DIST)
      OMEGK = DIST1 / 3.
      DIST  = 0.
      DO 34 I=1,3
         DIST = DIST +  ( XYZG(I,INDIC(3)) - XYZDRO(I) )**2
   34 CONTINUE
      ALPHK = 1. / ( DIST**BETA )
      ALPHA = ALPHA + OMEGK * ALPHK
C     --- S4 :
      NUM1 = MAT(1,0,N2P1,0)
      NUM2 = MAT(1,0,N2,0)
      DIST = 0.
      DO 41 I=1,3
         DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
   41 CONTINUE
      DIST1 = SQRT(DIST)
      DIST  = 0.
      NUM2 = MAT(1,1,N2P1,0)
      DO 42 I=1,3
         DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
   42 CONTINUE
      DIST1 = DIST1 + SQRT(DIST)
      DIST  = 0.
      NUM2 = MAT(1,0,N2P1,1)
      DO 43 I=1,3
         DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
   43 CONTINUE
      DIST1 = DIST1 + SQRT(DIST)
      OMEGK = DIST1 / 3.
      DIST  = 0.
      DO 44 I=1,3
         DIST = DIST +  ( XYZG(I,INDIC(4)) - XYZDRO(I) )**2
   44 CONTINUE
      ALPHK = 1. / ( DIST**BETA )
      ALPHA = ALPHA + OMEGK * ALPHK
C     --- S5 :
      NUM1 = MAT(1,0,0,N3P1)
      NUM2 = MAT(1,0,0,N3)
      DIST = 0.
      DO 51 I=1,3
         DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
   51 CONTINUE
      DIST1 = SQRT(DIST)
      DIST  = 0.
      NUM2 = MAT(1,0,1,N3P1)
      DO 52 I=1,3
         DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
   52 CONTINUE
      DIST1 = DIST1 + SQRT(DIST)
      DIST  = 0.
      NUM2 = MAT(1,1,0,N3P1)
      DO 53 I=1,3
         DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
   53 CONTINUE
      DIST1 = DIST1 + SQRT(DIST)
      OMEGK = DIST1 / 3.
      DIST  = 0.
      DO 54 I=1,3
         DIST = DIST +  ( XYZG(I,INDIC(5)) - XYZDRO(I) )**2
   54 CONTINUE
      ALPHK = 1. / ( DIST**BETA )
      ALPHA = ALPHA + OMEGK * ALPHK
C     --- S6 :
      NUM1 = MAT(1,N1P1,0,N3P1)
      NUM2 = MAT(1,N1P1,0,N3)
      DIST = 0.
      DO 61 I=1,3
         DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
   61 CONTINUE
      DIST1 = SQRT(DIST)
      DIST  = 0.
      NUM2 = MAT(1,N1,0,N3P1)
      DO 62 I=1,3
         DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
   62 CONTINUE
      DIST1 = DIST1 + SQRT(DIST)
      DIST  = 0.
      NUM2 = MAT(1,N1P1,1,N3P1)
      DO 63 I=1,3
         DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
   63 CONTINUE
      DIST1 = DIST1 + SQRT(DIST)
      OMEGK = DIST1 / 3.
      DIST  = 0.
      DO 64 I=1,3
         DIST = DIST +  ( XYZG(I,INDIC(6)) - XYZDRO(I) )**2
   64 CONTINUE
      ALPHK = 1. / ( DIST**BETA )
      ALPHA = ALPHA + OMEGK * ALPHK
C     --- S7 :
      NUM1 = MAT(1,N1P1,N2P1,N3P1)
      NUM2 = MAT(1,N1P1,N2P1,N3)
      DIST = 0.
      DO 71 I=1,3
         DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
   71 CONTINUE
      DIST1 = SQRT(DIST)
      DIST  = 0.
      NUM2 = MAT(1,N1P1,N2,N3P1)
      DO 72 I=1,3
         DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
   72 CONTINUE
      DIST1 = DIST1 + SQRT(DIST)
      DIST  = 0.
      NUM2 = MAT(1,N1,N2P1,N3P1)
      DO 73 I=1,3
         DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
   73 CONTINUE
      DIST1 = DIST1 + SQRT(DIST)
      OMEGK = DIST1 / 3.
      DIST  = 0.
      DO 74 I=1,3
         DIST = DIST +  ( XYZG(I,INDIC(7)) - XYZDRO(I) )**2
   74 CONTINUE
      ALPHK = 1. / ( DIST**BETA )
      ALPHA = ALPHA + OMEGK * ALPHK
C     --- S8 :
      NUM1 = MAT(1,0,N2P1,N3P1)
      NUM2 = MAT(1,0,N2P1,N3)
      DIST = 0.
      DO 81 I=1,3
         DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
   81 CONTINUE
      DIST1 = SQRT(DIST)
      DIST  = 0.
      NUM2 = MAT(1,0,N2,N3P1)
      DO 82 I=1,3
         DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
   82 CONTINUE
      DIST1 = DIST1 + SQRT(DIST)
      DIST  = 0.
      NUM2 = MAT(1,1,N2P1,N3P1)
      DO 83 I=1,3
         DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
   83 CONTINUE
      DIST1 = DIST1 + SQRT(DIST)
      OMEGK = DIST1 / 3.
      DIST  = 0.
      DO 84 I=1,3
         DIST = DIST +  ( XYZG(I,INDIC(8)) - XYZDRO(I) )**2
   84 CONTINUE
      ALPHK = 1. / ( DIST**BETA )
      ALPHA = ALPHA + OMEGK * ALPHK
C     --------------------------------------------------
C     ------   LES 12 ARETES ( HORS EXTREMITES )  ------
C     --------------------------------------------------
C     --- A1 :
      DO 501 K=1,N1
         XH = K  / ( N1 + 1. )
         YH = 0.
         ZH = 0.
         CALL TRANQ1(XH,YH,ZH,INDIC,XYZG,XYZREF)
         NUM1 = MAT(1,K,0,0)
         NUM2 = MAT(1,K-1,0,0)
         DIST = 0.
         DO 511 I=1,3
            DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  511    CONTINUE
         DIST1 = SQRT(DIST)
         DIST  = 0.
         NUM2 = MAT(1,K+1,0,0)
         DO 512 I=1,3
            DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  512    CONTINUE
         DIST1 = DIST1 + SQRT(DIST)
         OMEGK = DIST1 / 2.
         DIST  = 0.
         DO 514 I=1,3
            DIST = DIST +  ( XYZREF(I) - XYZDRO(I) )**2
  514    CONTINUE
         ALPHK = 1. / ( DIST**BETA )
         ALPHA = ALPHA + OMEGK * ALPHK
         DO 515 I=1,3
            DEFO(I) = DEFO(I) + OMEGK*ALPHK*( XYZG(I,NUM1) - XYZREF(I) )
  515    CONTINUE
  501 CONTINUE
C     --- A2 :
      DO 502 K=1,N2
         XH = 1.
         YH = K / ( N2 + 1. )
         ZH = 0.
         CALL TRANQ1(XH,YH,ZH,INDIC,XYZG,XYZREF)
         NUM1 = MAT(1,N1P1,K,0)
         NUM2 = MAT(1,N1P1,K-1,0)
         DIST = 0.
         DO 521 I=1,3
            DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  521    CONTINUE
         DIST1 = SQRT(DIST)
         DIST  = 0.
         NUM2 = MAT(1,N1P1,K+1,0)
         DO 522 I=1,3
            DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  522    CONTINUE
         DIST1 = DIST1 + SQRT(DIST)
         OMEGK = DIST1 / 2.
         DIST  = 0.
         DO 524 I=1,3
            DIST = DIST +  ( XYZREF(I) - XYZDRO(I) )**2
  524    CONTINUE
         ALPHK = 1. / ( DIST**BETA )
         ALPHA = ALPHA + OMEGK * ALPHK
         DO 525 I=1,3
            DEFO(I) = DEFO(I) + OMEGK*ALPHK*( XYZG(I,NUM1) - XYZREF(I) )
  525    CONTINUE
  502 CONTINUE
C     --- A3 :
      DO 503 K=1,N1
         XH =  K / ( N1 + 1. )
         YH = 1.
         ZH = 0.
         CALL TRANQ1(XH,YH,ZH,INDIC,XYZG,XYZREF)
         NUM1 = MAT(1,K,N2P1,0)
         NUM2 = MAT(1,K-1,N2P1,0)
         DIST = 0.
         DO 531 I=1,3
            DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  531    CONTINUE
         DIST1 = SQRT(DIST)
         DIST  = 0.
         NUM2 = MAT(1,K+1,N2P1,0)
         DO 532 I=1,3
            DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  532    CONTINUE
         DIST1 = DIST1 + SQRT(DIST)
         OMEGK = DIST1 / 2.
         DIST  = 0.
         DO 534 I=1,3
            DIST = DIST +  ( XYZREF(I) - XYZDRO(I) )**2
  534    CONTINUE
         ALPHK = 1. / ( DIST**BETA )
         ALPHA = ALPHA + OMEGK * ALPHK
         DO 535 I=1,3
            DEFO(I) = DEFO(I) + OMEGK*ALPHK*( XYZG(I,NUM1) - XYZREF(I) )
  535    CONTINUE
  503 CONTINUE
C     --- A4 :
      DO 504 K=1,N2
         XH = 0.
         YH = K / ( N2 + 1. )
         ZH = 0.
         CALL TRANQ1(XH,YH,ZH,INDIC,XYZG,XYZREF)
         NUM1 = MAT(1,0,K,0)
         NUM2 = MAT(1,0,K-1,0)
         DIST = 0.
         DO 541 I=1,3
            DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  541    CONTINUE
         DIST1 = SQRT(DIST)
         DIST  = 0.
         NUM2 = MAT(1,0,K+1,0)
         DO 542 I=1,3
            DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  542    CONTINUE
         DIST1 = DIST1 + SQRT(DIST)
         OMEGK = DIST1 / 2.
         DIST  = 0.
         DO 544 I=1,3
            DIST = DIST +  ( XYZREF(I) - XYZDRO(I) )**2
  544    CONTINUE
         ALPHK = 1. / ( DIST**BETA )
         ALPHA = ALPHA + OMEGK * ALPHK
         DO 545 I=1,3
            DEFO(I) = DEFO(I) + OMEGK*ALPHK*( XYZG(I,NUM1) - XYZREF(I) )
  545    CONTINUE
  504 CONTINUE
C     --- A5 :
      DO 505 K=1,N3
         XH = 0.
         YH = 0.
         ZH = K / ( N3 + 1. )
         CALL TRANQ1(XH,YH,ZH,INDIC,XYZG,XYZREF)
         NUM1 = MAT(1,0,0,K)
         NUM2 = MAT(1,0,0,K-1)
         DIST = 0.
         DO 551 I=1,3
            DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  551    CONTINUE
         DIST1 = SQRT(DIST)
         DIST  = 0.
         NUM2 = MAT(1,0,0,K+1)
         DO 552 I=1,3
            DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  552    CONTINUE
         DIST1 = DIST1 + SQRT(DIST)
         OMEGK = DIST1 / 2.
         DIST  = 0.
         DO 554 I=1,3
            DIST = DIST +  ( XYZREF(I) - XYZDRO(I) )**2
  554    CONTINUE
         ALPHK = 1. / ( DIST**BETA )
         ALPHA = ALPHA + OMEGK * ALPHK
         DO 555 I=1,3
            DEFO(I) = DEFO(I) + OMEGK*ALPHK*( XYZG(I,NUM1) - XYZREF(I) )
  555    CONTINUE
  505 CONTINUE
C     --- A6 :
      DO 506 K=1,N3
         XH = 1.
         YH = 0.
         ZH = K / ( N3 + 1. )
         CALL TRANQ1(XH,YH,ZH,INDIC,XYZG,XYZREF)
         NUM1 = MAT(1,N1P1,0,K)
         NUM2 = MAT(1,N1P1,0,K-1)
         DIST = 0.
         DO 561 I=1,3
            DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  561    CONTINUE
         DIST1 = SQRT(DIST)
         DIST  = 0.
         NUM2 = MAT(1,N1P1,0,K+1)
         DO 562 I=1,3
            DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  562    CONTINUE
         DIST1 = DIST1 + SQRT(DIST)
         OMEGK = DIST1 / 2.
         DIST  = 0.
         DO 564 I=1,3
            DIST = DIST +  ( XYZREF(I) - XYZDRO(I) )**2
  564    CONTINUE
         ALPHK = 1. / ( DIST**BETA )
         ALPHA = ALPHA + OMEGK * ALPHK
         DO 565 I=1,3
            DEFO(I) = DEFO(I) + OMEGK*ALPHK*( XYZG(I,NUM1) - XYZREF(I) )
  565    CONTINUE
  506 CONTINUE
C     --- A7 :
      DO 507 K=1,N3
         XH = 1.
         YH = 1.
         ZH = K  / ( N3 + 1. )
         CALL TRANQ1(XH,YH,ZH,INDIC,XYZG,XYZREF)
         NUM1 = MAT(1,N1P1,N2P1,K)
         NUM2 = MAT(1,N1P1,N2P1,K-1)
         DIST = 0.
         DO 571 I=1,3
            DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  571    CONTINUE
         DIST1 = SQRT(DIST)
         DIST  = 0.
         NUM2 = MAT(1,N1P1,N2P1,K+1)
         DO 572 I=1,3
            DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  572    CONTINUE
         DIST1 = DIST1 + SQRT(DIST)
         OMEGK = DIST1 / 2.
         DIST  = 0.
         DO 574 I=1,3
            DIST = DIST +  ( XYZREF(I) - XYZDRO(I) )**2
  574    CONTINUE
         ALPHK = 1. / ( DIST**BETA )
         ALPHA = ALPHA + OMEGK * ALPHK
         DO 575 I=1,3
            DEFO(I) = DEFO(I) + OMEGK*ALPHK*( XYZG(I,NUM1) - XYZREF(I) )
  575    CONTINUE
  507 CONTINUE
C     --- A8 :
      DO 508 K=1,N3
         XH = 0.
         YH = 1.
         ZH = K / ( N3 + 1. )
         CALL TRANQ1(XH,YH,ZH,INDIC,XYZG,XYZREF)
         NUM1 = MAT(1,0,N2P1,K)
         NUM2 = MAT(1,0,N2P1,K-1)
         DIST = 0.
         DO 581 I=1,3
            DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  581    CONTINUE
         DIST1 = SQRT(DIST)
         DIST  = 0.
         NUM2 = MAT(1,0,N2P1,K+1)
         DO 582 I=1,3
            DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  582    CONTINUE
         DIST1 = DIST1 + SQRT(DIST)
         OMEGK = DIST1 / 2.
         DIST  = 0.
         DO 584 I=1,3
            DIST = DIST +  ( XYZREF(I) - XYZDRO(I) )**2
  584    CONTINUE
         ALPHK = 1. / ( DIST**BETA )
         ALPHA = ALPHA + OMEGK * ALPHK
         DO 585 I=1,3
            DEFO(I) = DEFO(I) + OMEGK*ALPHK*( XYZG(I,NUM1) - XYZREF(I) )
  585    CONTINUE
  508 CONTINUE
C     --- A9 :
      DO 509 K=1,N1
         XH = K  / ( N1 + 1. )
         YH = 0.
         ZH = 1.
         CALL TRANQ1(XH,YH,ZH,INDIC,XYZG,XYZREF)
         NUM1 = MAT(1,K,0,N3P1)
         NUM2 = MAT(1,K-1,0,N3P1)
         DIST = 0.
         DO 591 I=1,3
            DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  591    CONTINUE
         DIST1 = SQRT(DIST)
         DIST  = 0.
         NUM2 = MAT(1,K+1,0,N3P1)
         DO 592 I=1,3
            DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  592    CONTINUE
         DIST1 = DIST1 + SQRT(DIST)
         OMEGK = DIST1 / 2.
         DIST  = 0.
         DO 594 I=1,3
            DIST = DIST +  ( XYZREF(I) - XYZDRO(I) )**2
  594    CONTINUE
         ALPHK = 1. / ( DIST**BETA )
         ALPHA = ALPHA + OMEGK * ALPHK
         DO 595 I=1,3
            DEFO(I) = DEFO(I) + OMEGK*ALPHK*( XYZG(I,NUM1) - XYZREF(I) )
  595    CONTINUE
  509 CONTINUE
C     --- A10 :
      DO 702 K=1,N2
         XH = 1.
         YH = K / ( N2 + 1. )
         ZH = 1.
         CALL TRANQ1(XH,YH,ZH,INDIC,XYZG,XYZREF)
         NUM1 = MAT(1,N1P1,K,N3P1)
         NUM2 = MAT(1,N1P1,K-1,N3P1)
         DIST = 0.
         DO 721 I=1,3
            DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  721    CONTINUE
         DIST1 = SQRT(DIST)
         DIST  = 0.
         NUM2 = MAT(1,N1P1,K+1,N3P1)
         DO 722 I=1,3
            DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  722    CONTINUE
         DIST1 = DIST1 + SQRT(DIST)
         OMEGK = DIST1 / 2.
         DIST  = 0.
         DO 724 I=1,3
            DIST = DIST +  ( XYZREF(I) - XYZDRO(I) )**2
  724    CONTINUE
         ALPHK = 1. / ( DIST**BETA )
         ALPHA = ALPHA + OMEGK * ALPHK
         DO 727 I=1,3
            DEFO(I) = DEFO(I) + OMEGK*ALPHK*( XYZG(I,NUM1) - XYZREF(I) )
  727    CONTINUE
  702 CONTINUE
C     --- A11 :
      DO 703 K=1,N1
         XH =  K / ( N1 + 1. )
         YH = 1.
         ZH = 1.
         CALL TRANQ1(XH,YH,ZH,INDIC,XYZG,XYZREF)
         NUM1 = MAT(1,K,N2P1,N3P1)
         NUM2 = MAT(1,K-1,N2P1,N3P1)
         DIST = 0.
         DO 731 I=1,3
            DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  731    CONTINUE
         DIST1 = SQRT(DIST)
         DIST  = 0.
         NUM2 = MAT(1,K+1,N2P1,N3P1)
         DO 732 I=1,3
            DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  732    CONTINUE
         DIST1 = DIST1 + SQRT(DIST)
         OMEGK = DIST1 / 2.
         DIST  = 0.
         DO 734 I=1,3
            DIST = DIST +  ( XYZREF(I) - XYZDRO(I) )**2
  734    CONTINUE
         ALPHK = 1. / ( DIST**BETA )
         ALPHA = ALPHA + OMEGK * ALPHK
         DO 737 I=1,3
            DEFO(I) = DEFO(I) + OMEGK*ALPHK*( XYZG(I,NUM1) - XYZREF(I) )
  737    CONTINUE
  703 CONTINUE
C     --- A12 :
      DO 704 K=1,N2
         XH = 0.
         YH = K / ( N2 + 1. )
         ZH = 1.
         CALL TRANQ1(XH,YH,ZH,INDIC,XYZG,XYZREF)
         NUM1 = MAT(1,0,K,N3P1)
         NUM2 = MAT(1,0,K-1,N3P1)
         DIST = 0.
         DO 741 I=1,3
            DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  741    CONTINUE
         DIST1 = SQRT(DIST)
         DIST  = 0.
         NUM2 = MAT(1,0,K+1,N3P1)
         DO 742 I=1,3
            DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  742    CONTINUE
         DIST1 = DIST1 + SQRT(DIST)
         OMEGK = DIST1 / 2.
         DIST  = 0.
         DO 744 I=1,3
            DIST = DIST +  ( XYZREF(I) - XYZDRO(I) )**2
  744    CONTINUE
         ALPHK = 1. / ( DIST**BETA )
         ALPHA = ALPHA + OMEGK * ALPHK
         DO 747 I=1,3
            DEFO(I) = DEFO(I) + OMEGK*ALPHK*( XYZG(I,NUM1) - XYZREF(I) )
  747    CONTINUE
  704 CONTINUE
C     -----------------------------------------------
C     ------   LES 6 FACES  ( HORS CONTOURS )  ------
C     -----------------------------------------------
C     --- F1 :
      DO 601 II=1,N1
         DO 601 J=1,N2
            XH = II / ( N1 + 1. )
            YH =  J / ( N2 + 1. )
            ZH = 0.
            CALL TRANQ1(XH,YH,ZH,INDIC,XYZG,XYZREF)
            NUM1 = MAT(1,II,J,0)
            NUM2 = MAT(1,II,J-1,0)
            DIST = 0.
            DO 611 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  611       CONTINUE
            DIST1 = SQRT(DIST)
            DIST  = 0.
            NUM2 = MAT(1,II,J+1,0)
            DO 612 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  612       CONTINUE
            DIST1 = DIST1 + SQRT(DIST)
            DIST  = 0.
            NUM2 = MAT(1,II+1,J,0)
            DO 613 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  613       CONTINUE
            DIST1 = DIST1 + SQRT(DIST)
            DIST  = 0.
            NUM2 = MAT(1,II-1,J,0)
            DO 614 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  614       CONTINUE
            DIST1 = DIST1 + SQRT(DIST)
            OMEGK = DIST1 / 4.
            DIST  = 0.
            DO 617 I=1,3
               DIST = DIST +  ( XYZREF(I) - XYZDRO(I) )**2
  617       CONTINUE
            ALPHK = 1. / ( DIST**BETA )
            ALPHA = ALPHA + OMEGK * ALPHK
            DO 618 I=1,3
            DEFO(I) = DEFO(I) + OMEGK*ALPHK*( XYZG(I,NUM1) - XYZREF(I) )
  618       CONTINUE
  601 CONTINUE
C     --- F2 :
      DO 602 J=1,N2
         DO 602 K=1,N3
            XH = 0.
            YH = J / ( N2 + 1. )
            ZH = K / ( N3 + 1. )
            CALL TRANQ1(XH,YH,ZH,INDIC,XYZG,XYZREF)
            NUM1 = MAT(1,0,J,K)
            NUM2 = MAT(1,0,J,K-1)
            DIST = 0.
            DO 621 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  621       CONTINUE
            DIST1 = SQRT(DIST)
            DIST  = 0.
            NUM2 = MAT(1,0,J,K+1)
            DO 622 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  622       CONTINUE
            DIST1 = DIST1 + SQRT(DIST)
            DIST  = 0.
            NUM2 = MAT(1,0,J-1,K)
            DO 623 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  623       CONTINUE
            DIST1 = DIST1 + SQRT(DIST)
            DIST  = 0.
            NUM2 = MAT(1,0,J+1,K)
            DO 624 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  624       CONTINUE
            DIST1 = DIST1 + SQRT(DIST)
            OMEGK = DIST1 / 4.
            DIST  = 0.
            DO 627 I=1,3
               DIST = DIST +  ( XYZREF(I) - XYZDRO(I) )**2
  627       CONTINUE
            ALPHK = 1. / ( DIST**BETA )
            ALPHA = ALPHA + OMEGK * ALPHK
            DO 628 I=1,3
            DEFO(I) = DEFO(I) + OMEGK*ALPHK*( XYZG(I,NUM1) - XYZREF(I) )
  628       CONTINUE
  602 CONTINUE
C     --- F3 :
      DO 603 II=1,N1
         DO 603 K=1,N3
            XH = II / ( N1 + 1. )
            YH = 0.
            ZH = K / ( N3 + 1. )
            CALL TRANQ1(XH,YH,ZH,INDIC,XYZG,XYZREF)
            NUM1 = MAT(1,II,0,K)
            NUM2 = MAT(1,II,0,K-1)
            DIST = 0.
            DO 631 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  631       CONTINUE
            DIST1 = SQRT(DIST)
            DIST  = 0.
            NUM2 = MAT(1,II,0,K+1)
            DO 632 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  632       CONTINUE
            DIST1 = DIST1 + SQRT(DIST)
            DIST  = 0.
            NUM2 = MAT(1,II-1,0,K)
            DO 633 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  633       CONTINUE
            DIST1 = DIST1 + SQRT(DIST)
            DIST  = 0.
            NUM2 = MAT(1,II+1,0,K)
            DO 634 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  634       CONTINUE
            DIST1 = DIST1 + SQRT(DIST)
            OMEGK = DIST1 / 4.
            DIST  = 0.
            DO 637 I=1,3
               DIST = DIST +  ( XYZREF(I) - XYZDRO(I) )**2
  637       CONTINUE
            ALPHK = 1. / ( DIST**BETA )
            ALPHA = ALPHA + OMEGK * ALPHK
            DO 638 I=1,3
            DEFO(I) = DEFO(I) + OMEGK*ALPHK*( XYZG(I,NUM1) - XYZREF(I) )
  638       CONTINUE
  603 CONTINUE
C     --- F4 :
      DO 604 II=1,N1
         DO 604 J=1,N2
            XH = II / ( N1 + 1. )
            YH =  J / ( N2 + 1. )
            ZH = 1.
            CALL TRANQ1(XH,YH,ZH,INDIC,XYZG,XYZREF)
            NUM1 = MAT(1,II,J,N3P1)
            NUM2 = MAT(1,II,J-1,N3P1)
            DIST = 0.
            DO 641 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  641       CONTINUE
            DIST1 = SQRT(DIST)
            DIST  = 0.
            NUM2 = MAT(1,II,J+1,N3P1)
            DO 642 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  642       CONTINUE
            DIST1 = DIST1 + SQRT(DIST)
            DIST  = 0.
            NUM2 = MAT(1,II+1,J,N3P1)
            DO 643 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  643       CONTINUE
            DIST1 = DIST1 + SQRT(DIST)
            DIST  = 0.
            NUM2 = MAT(1,II-1,J,N3P1)
            DO 644 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  644       CONTINUE
            DIST1 = DIST1 + SQRT(DIST)
            OMEGK = DIST1 / 4.
            DIST  = 0.
            DO 647 I=1,3
               DIST = DIST +  ( XYZREF(I) - XYZDRO(I) )**2
  647       CONTINUE
            ALPHK = 1. / ( DIST**BETA )
            ALPHA = ALPHA + OMEGK * ALPHK
            DO 648 I=1,3
            DEFO(I) = DEFO(I) + OMEGK*ALPHK*( XYZG(I,NUM1) - XYZREF(I) )
  648       CONTINUE
  604 CONTINUE
C   --- F5 :
      DO 605 J=1,N2
         DO 605 K=1,N3
            XH = 1.
            YH = J / ( N2 + 1. )
            ZH = K / ( N3 + 1. )
            CALL TRANQ1(XH,YH,ZH,INDIC,XYZG,XYZREF)
            NUM1 = MAT(1,N1P1,J,K)
            NUM2 = MAT(1,N1P1,J,K+1)
            DIST = 0.
            DO 651 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  651       CONTINUE
            DIST1 = SQRT(DIST)
            DIST  = 0.
            NUM2 = MAT(1,N1P1,J,K-1)
            DO 652 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  652       CONTINUE
            DIST1 = DIST1 + SQRT(DIST)
            DIST  = 0.
            NUM2 = MAT(1,N1P1,J-1,K)
            DO 653 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  653       CONTINUE
            DIST1 = DIST1 + SQRT(DIST)
            DIST  = 0.
            NUM2 = MAT(1,N1P1,J+1,K)
            DO 654 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  654       CONTINUE
            DIST1 = DIST1 + SQRT(DIST)
            OMEGK = DIST1 / 4.
            DIST  = 0.
            DO 657 I=1,3
               DIST = DIST +  ( XYZREF(I) - XYZDRO(I) )**2
  657       CONTINUE
            ALPHK = 1. / ( DIST**BETA )
            ALPHA = ALPHA + OMEGK * ALPHK
            DO 658 I=1,3
            DEFO(I) = DEFO(I) + OMEGK*ALPHK*( XYZG(I,NUM1) - XYZREF(I) )
  658       CONTINUE
  605 CONTINUE
C   --- F6 :
      DO 606 II=1,N1
         DO 606 K=1,N3
            XH = II / ( N1 + 1. )
            YH = 1.
            ZH = K  / ( N3 + 1. )
            CALL TRANQ1(XH,YH,ZH,INDIC,XYZG,XYZREF)
            NUM1 = MAT(1,II,N2P1,K)
            NUM2 = MAT(1,II,N2P1,K-1)
            DIST = 0.
            DO 661 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  661       CONTINUE
            DIST1 = SQRT(DIST)
            DIST  = 0.
            NUM2 = MAT(1,II,N2P1,K+1)
            DO 662 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  662       CONTINUE
            DIST1 = DIST1 + SQRT(DIST)
            DIST  = 0.
            NUM2 = MAT(1,II-1,N2P1,K)
            DO 663 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  663       CONTINUE
            DIST1 = DIST1 + SQRT(DIST)
            DIST  = 0.
            NUM2 = MAT(1,II+1,N2P1,K)
            DO 664 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  664       CONTINUE
            DIST1 = DIST1 + SQRT(DIST)
            OMEGK = DIST1 / 4.
            DIST  = 0.
            DO 667 I=1,3
               DIST = DIST +  ( XYZREF(I) - XYZDRO(I) )**2
  667       CONTINUE
            ALPHK = 1. / ( DIST**BETA )
            ALPHA = ALPHA + OMEGK * ALPHK
            DO 668 I=1,3
            DEFO(I) = DEFO(I) + OMEGK*ALPHK*( XYZG(I,NUM1) - XYZREF(I) )
  668       CONTINUE
  606 CONTINUE
C     ------   POINT REEL   ------
      DO 2 I=1,3
         XYZG(I,NUMERO) = XYZDRO(I) + DEFO(I) / ALPHA
    2 CONTINUE
C
      IF ( IMPRE .LT. 0 ) THEN
         WRITE (IMPRIM,110) NUMERO,INDI,INDJ,INDK,(XYZG(K,NUMERO),K=1,3)
      END IF
      END
