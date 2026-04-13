      SUBROUTINE TETINT(N,XYZG,NUMERO,MAT,INDI,INDJ,INDK,IMPRE)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : CREATION DES POINTS INTERNES DANS UN TETRAEDRE
C     ---   ( METHODE A. MARROCCO )
C     ETAPE 1 : CHAPEAU    ==> REEL DROIT ( I.E. POLYNOMES P1 )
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
      INTEGER MAT(1:3,0:N+1,0:N+1,0:N+1),BETA
      INTEGER INDIC(4)
      REAL    XYZG(3,*)
      REAL XYZHAT(3),XYZDRO(3),XYZREF(3),DEFO(3)
  110 FORMAT(' TETINT : POINT INTERNE ',I6,' ( ',3I6,' ) : ',3G15.7)
C
      IMPRIM = IINFO('IMPRIMANTE')
C     STEP 1 --------------------------------------------------------
C     ------   POINT DE REFERENCE SUR LE TETRAEDRE UNITE       ------
C     ------   NUMEROS GLOBAUX DES 6 SOMMETS                   ------
C     ------   CALCUL DE L'IMAGE DE XYZHAT , LE POINT INDI,J,K ------
C     ---------------------------------------------------------------
      XYZHAT(1)  = INDI / FLOAT( N + 1 )
      XYZHAT(2)  = INDJ / FLOAT( N + 1 )
      XYZHAT(3)  = INDK / FLOAT( N + 1 )
      XH = XYZHAT(1)
      YH = XYZHAT(2)
      ZH = XYZHAT(3)
      INDIC(1) = MAT(1,0  ,0   ,0)
      INDIC(2) = MAT(1,N+1,0   ,0)
      INDIC(3) = MAT(1,0   ,N+1,0)
      INDIC(4) = MAT(1,0   ,0   ,N+1)
C     ------        TRANSFORMATION P1 DE XYZHAT                ------
      CALL TRANP1(XH,YH,ZH,INDIC,XYZG,XYZDRO)
C     STEP 2 --------------------------------------------------------
C     ------      CALCUL DES DEFORMATIONS                      ------
C     ---------------------------------------------------------------
      ALPHA = 0.
      BETA  = 4
      DO 1 I=1,3
         DEFO(I) = 0.
    1 CONTINUE
C     ---------------------------------------------
C     ------   CONTRIBUTIONS DES 4 SOMMETS   ------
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
      DIST  = SQRT( DIST )
      ALPHK = 1. / ( DIST**BETA )
      ALPHA = ALPHA + OMEGK * ALPHK
C     --- S2 :
      NUM1 = MAT(1,N+1,0,0)
      NUM2 = MAT(1,N,0,0)
      DIST = 0.
      DO 21 I=1,3
         DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
   21 CONTINUE
      DIST1 = SQRT(DIST)
      DIST  = 0.
      NUM2 = MAT(1,N,1,0)
      DO 22 I=1,3
         DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
   22 CONTINUE
      DIST1 = DIST1 + SQRT(DIST)
      DIST  = 0.
      NUM2 = MAT(1,N,0,1)
      DO 23 I=1,3
         DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
   23 CONTINUE
      DIST1 = DIST1 + SQRT(DIST)
      OMEGK = DIST1 / 3.
      DIST  = 0.
      DO 24 I=1,3
         DIST = DIST +  ( XYZG(I,INDIC(2)) - XYZDRO(I) )**2
   24 CONTINUE
      DIST = SQRT( DIST )
      ALPHK = 1. / ( DIST**BETA )
      ALPHA = ALPHA + OMEGK * ALPHK
C     --- S3 :
      NUM1 = MAT(1,0,N+1,0)
      NUM2 = MAT(1,0,N,0)
      DIST = 0.
      DO 31 I=1,3
         DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
   31 CONTINUE
      DIST1 = SQRT(DIST)
      DIST  = 0.
      NUM2 = MAT(1,1,N,0)
      DO 32 I=1,3
         DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
   32 CONTINUE
      DIST1 = DIST1 + SQRT(DIST)
      DIST  = 0.
      NUM2 = MAT(1,0,N,1)
      DO 33 I=1,3
         DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
   33 CONTINUE
      DIST1 = DIST1 + SQRT(DIST)
      OMEGK = DIST1 / 3.
      DIST  = 0.
      DO 34 I=1,3
         DIST = DIST +  ( XYZG(I,INDIC(3)) - XYZDRO(I) )**2
   34 CONTINUE
      DIST = SQRT( DIST )
      ALPHK = 1. / ( DIST**BETA )
      ALPHA = ALPHA + OMEGK * ALPHK
C     --- S4 :
      NUM1 = MAT(1,0,0,N+1)
      NUM2 = MAT(1,0,0,N)
      DIST = 0.
      DO 41 I=1,3
         DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
   41 CONTINUE
      DIST1 = SQRT(DIST)
      DIST  = 0.
      NUM2 = MAT(1,1,0,N)
      DO 42 I=1,3
         DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
   42 CONTINUE
      DIST1 = DIST1 + SQRT(DIST)
      DIST  = 0.
      NUM2 = MAT(1,0,1,N)
      DO 43 I=1,3
         DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
   43 CONTINUE
      DIST1 = DIST1 + SQRT(DIST)
      OMEGK = DIST1 / 3.
      DIST  = 0.
      DO 44 I=1,3
         DIST = DIST +  ( XYZG(I,INDIC(4)) - XYZDRO(I) )**2
   44 CONTINUE
      DIST = SQRT( DIST )
      ALPHK = 1. / ( DIST**BETA )
      ALPHA = ALPHA + OMEGK * ALPHK
C     --------------------------------------------------
C     ------   LES 6 ARETES  ( HORS EXTREMITES )  ------
C     --------------------------------------------------
C     --- A1 :
      DO 51 K=1,N
         XH = K  / ( N + 1. )
         YH = 0.
         ZH = 0.
         CALL TRANP1(XH,YH,ZH,INDIC,XYZG,XYZREF)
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
         DIST = SQRT( DIST )
         ALPHK = 1. / ( DIST**BETA )
         ALPHA = ALPHA + OMEGK * ALPHK
         DO 515 I=1,3
            DEFO(I) = DEFO(I) + OMEGK*ALPHK*( XYZG(I,NUM1) - XYZREF(I) )
  515    CONTINUE
   51 CONTINUE
C     --- A2 :
      DO 52 K=1,N
         XH = (N + 1 - K ) / ( N + 1. )
         YH = K            / ( N + 1. )
         ZH = 0.
         CALL TRANP1(XH,YH,ZH,INDIC,XYZG,XYZREF)
         NUM1 = MAT(1,N+1-K,K,0)
         NUM2 = MAT(1,N+2-K,K-1,0)
         DIST = 0.
         DO 521 I=1,3
            DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  521    CONTINUE
         DIST1 = SQRT(DIST)
         DIST  = 0.
         NUM2 = MAT(1,N-K,K+1,0)
         DO 522 I=1,3
            DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  522    CONTINUE
         DIST1 = DIST1 + SQRT(DIST)
         OMEGK = DIST1 / 2.
         DIST  = 0.
         DO 524 I=1,3
            DIST = DIST +  ( XYZREF(I) - XYZDRO(I) )**2
  524    CONTINUE
         DIST = SQRT( DIST )
         ALPHK = 1. / ( DIST**BETA )
         ALPHA = ALPHA + OMEGK * ALPHK
         DO 525 I=1,3
            DEFO(I) = DEFO(I) + OMEGK*ALPHK*( XYZG(I,NUM1) - XYZREF(I) )
  525    CONTINUE
   52 CONTINUE
C     --- A3 :
      DO 53 K=1,N
         XH = 0.
         YH = K / ( N + 1. )
         ZH = 0.
         CALL TRANP1(XH,YH,ZH,INDIC,XYZG,XYZREF)
         NUM1 = MAT(1,0,K,0)
         NUM2 = MAT(1,0,K-1,0)
         DIST = 0.
         DO 531 I=1,3
            DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  531    CONTINUE
         DIST1 = SQRT(DIST)
         DIST  = 0.
         NUM2 = MAT(1,0,K+1,0)
         DO 532 I=1,3
            DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  532    CONTINUE
         DIST1 = DIST1 + SQRT(DIST)
         OMEGK = DIST1 / 2.
         DIST  = 0.
         DO 534 I=1,3
            DIST = DIST +  ( XYZREF(I) - XYZDRO(I) )**2
  534    CONTINUE
         DIST = SQRT( DIST )
         ALPHK = 1. / ( DIST**BETA )
         ALPHA = ALPHA + OMEGK * ALPHK
         DO 535 I=1,3
            DEFO(I) = DEFO(I) + OMEGK*ALPHK*( XYZG(I,NUM1) - XYZREF(I) )
  535    CONTINUE
   53 CONTINUE
C     --- A4 :
      DO 54 K=1,N
         XH = 0.
         YH = 0.
         ZH = K / ( N + 1. )
         CALL TRANP1(XH,YH,ZH,INDIC,XYZG,XYZREF)
         NUM1 = MAT(1,0,0,K)
         NUM2 = MAT(1,0,0,K-1)
         DIST = 0.
         DO 541 I=1,3
            DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  541    CONTINUE
         DIST1 = SQRT(DIST)
         DIST  = 0.
         NUM2 = MAT(1,0,0,K+1)
         DO 542 I=1,3
            DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  542    CONTINUE
         DIST1 = DIST1 + SQRT(DIST)
         OMEGK = DIST1 / 2.
         DIST  = 0.
         DO 544 I=1,3
            DIST = DIST +  ( XYZREF(I) - XYZDRO(I) )**2
  544    CONTINUE
         DIST = SQRT( DIST )
         ALPHK = 1. / ( DIST**BETA )
         ALPHA = ALPHA + OMEGK * ALPHK
         DO 545 I=1,3
            DEFO(I) = DEFO(I) + OMEGK*ALPHK*( XYZG(I,NUM1) - XYZREF(I) )
  545    CONTINUE
   54 CONTINUE
C     --- A5 :
      DO 55 K=1,N
         XH = ( N + 1 - K ) / ( N + 1. )
         YH = 0.
         ZH = K / ( N + 1. )
         CALL TRANP1(XH,YH,ZH,INDIC,XYZG,XYZREF)
         NUM1 = MAT(1,N+1-K,0,K)
         NUM2 = MAT(1,N+2-K,0,K-1)
         DIST = 0.
         DO 551 I=1,3
            DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  551    CONTINUE
         DIST1 = SQRT(DIST)
         DIST  = 0.
         NUM2 = MAT(1,N-K,0,K+1)
         DO 552 I=1,3
            DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  552    CONTINUE
         DIST1 = DIST1 + SQRT(DIST)
         OMEGK = DIST1 / 2.
         DIST  = 0.
         DO 554 I=1,3
            DIST = DIST +  ( XYZREF(I) - XYZDRO(I) )**2
  554    CONTINUE
         DIST = SQRT( DIST )
         ALPHK = 1. / ( DIST**BETA )
         ALPHA = ALPHA + OMEGK * ALPHK
         DO 555 I=1,3
            DEFO(I) = DEFO(I) + OMEGK*ALPHK*( XYZG(I,NUM1) - XYZREF(I) )
  555    CONTINUE
   55 CONTINUE
C     --- A6 :
      DO 56 K=1,N
         XH = 0.
         YH = ( N + 1 - K ) / ( N + 1. )
         ZH = K             / ( N + 1. )
         CALL TRANP1(XH,YH,ZH,INDIC,XYZG,XYZREF)
         NUM1 = MAT(1,0,N+1-K,K)
         NUM2 = MAT(1,0,N+2-K,K-1)
         DIST = 0.
         DO 561 I=1,3
            DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  561    CONTINUE
         DIST1 = SQRT(DIST)
         DIST  = 0.
         NUM2 = MAT(1,0,N-K,K+1)
         DO 562 I=1,3
            DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  562    CONTINUE
         DIST1 = DIST1 + SQRT(DIST)
         OMEGK = DIST1 / 2.
         DIST  = 0.
         DO 564 I=1,3
            DIST = DIST +  ( XYZREF(I) - XYZDRO(I) )**2
  564    CONTINUE
         DIST = SQRT( DIST )
         ALPHK = 1. / ( DIST**BETA )
         ALPHA = ALPHA + OMEGK * ALPHK
         DO 565 I=1,3
            DEFO(I) = DEFO(I) + OMEGK*ALPHK*( XYZG(I,NUM1) - XYZREF(I) )
  565    CONTINUE
   56 CONTINUE
C     -----------------------------------------------
C     ------   LES 4 FACES  ( HORS CONTOURS )  ------
C     -----------------------------------------------
C     --- F1 :
      NBRE = N
      DO 61 II=1,N-1
         NBRE = NBRE - 1
         DO 61 J=1,NBRE
            XH = II / ( N + 1. )
            YH =  J / ( N + 1. )
            ZH = 0.
            CALL TRANP1(XH,YH,ZH,INDIC,XYZG,XYZREF)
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
            NUM2 = MAT(1,II+1,J-1,0)
            DO 613 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  613       CONTINUE
            DIST1 = DIST1 + SQRT(DIST)
            DIST  = 0.
            NUM2 = MAT(1,II-1,J+1,0)
            DO 614 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  614       CONTINUE
            DIST1 = DIST1 + SQRT(DIST)
            DIST  = 0.
            NUM2 = MAT(1,II-1,J,0)
            DO 615 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  615       CONTINUE
            DIST1 = DIST1 + SQRT(DIST)
            DIST  = 0.
            NUM2 = MAT(1,II+1,J,0)
            DO 616 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  616       CONTINUE
            DIST1 = DIST1 + SQRT(DIST)
            OMEGK = DIST1 / 6.
            DIST  = 0.
            DO 617 I=1,3
               DIST = DIST +  ( XYZREF(I) - XYZDRO(I) )**2
  617       CONTINUE
            DIST = SQRT( DIST )
            ALPHK = 1. / ( DIST**BETA )
            ALPHA = ALPHA + OMEGK * ALPHK
            DO 618 I=1,3
            DEFO(I) = DEFO(I) + OMEGK*ALPHK*( XYZG(I,NUM1) - XYZREF(I) )
  618       CONTINUE
   61 CONTINUE
C     --- F2 :
      NBRE = N
      DO 62 KK=1,N-1
         NBRE = NBRE - 1
         DO 62 J=1,NBRE
            XH = 0.
            YH =  J / ( N + 1. )
            ZH = KK / ( N + 1. )
            CALL TRANP1(XH,YH,ZH,INDIC,XYZG,XYZREF)
            NUM1 = MAT(1,0,J,KK)
            NUM2 = MAT(1,0,J,KK-1)
            DIST = 0.
            DO 621 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  621       CONTINUE
            DIST1 = SQRT(DIST)
            DIST  = 0.
            NUM2 = MAT(1,0,J,KK+1)
            DO 622 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  622       CONTINUE
            DIST1 = DIST1 + SQRT(DIST)
            DIST  = 0.
            NUM2 = MAT(1,0,J+1,KK-1)
            DO 623 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  623       CONTINUE
            DIST1 = DIST1 + SQRT(DIST)
            DIST  = 0.
            NUM2 = MAT(1,0,J+1,KK)
            DO 624 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  624       CONTINUE
            DIST1 = DIST1 + SQRT(DIST)
            DIST  = 0.
            NUM2 = MAT(1,0,J-1,KK)
            DO 625 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  625       CONTINUE
            DIST1 = DIST1 + SQRT(DIST)
            DIST  = 0.
            NUM2 = MAT(1,0,J-1,KK+1)
            DO 626 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  626       CONTINUE
            DIST1 = DIST1 + SQRT(DIST)
            OMEGK = DIST1 / 6.
            DIST  = 0.
            DO 627 I=1,3
               DIST = DIST +  ( XYZREF(I) - XYZDRO(I) )**2
  627       CONTINUE
            DIST = SQRT( DIST )
            ALPHK = 1. / ( DIST**BETA )
            ALPHA = ALPHA + OMEGK * ALPHK
            DO 628 I=1,3
            DEFO(I) = DEFO(I) + OMEGK*ALPHK*( XYZG(I,NUM1) - XYZREF(I) )
  628       CONTINUE
   62 CONTINUE
C     --- F3 :
      NBRE = N
      DO 63 II=1,N-1
         NBRE = NBRE - 1
         DO 63 K=1,NBRE
            XH = II / ( N + 1. )
            YH = 0.
            ZH = K / ( N + 1. )
            CALL TRANP1(XH,YH,ZH,INDIC,XYZG,XYZREF)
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
            NUM2 = MAT(1,II+1,0,K)
            DO 633 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  633       CONTINUE
            DIST1 = DIST1 + SQRT(DIST)
            DIST  = 0.
            NUM2 = MAT(1,II+1,0,K-1)
            DO 634 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  634       CONTINUE
            DIST1 = DIST1 + SQRT(DIST)
            DIST  = 0.
            NUM2 = MAT(1,II-1,0,K)
            DO 635 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  635       CONTINUE
            DIST1 = DIST1 + SQRT(DIST)
            DIST  = 0.
            NUM2 = MAT(1,II-1,0,K+1)
            DO 636 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  636       CONTINUE
            DIST1 = DIST1 + SQRT(DIST)
            OMEGK = DIST1 / 6.
            DIST  = 0.
            DO 637 I=1,3
               DIST = DIST +  ( XYZREF(I) - XYZDRO(I) )**2
  637       CONTINUE
            DIST = SQRT( DIST )
            ALPHK = 1. / ( DIST**BETA )
            ALPHA = ALPHA + OMEGK * ALPHK
            DO 638 I=1,3
            DEFO(I) = DEFO(I) + OMEGK*ALPHK*( XYZG(I,NUM1) - XYZREF(I) )
  638       CONTINUE
   63 CONTINUE
C     --- F4 :
      NBRE = N
      DO 64 K=1,N-1
         NBRE = NBRE - 1
         DO 64 J=1,NBRE
            II = N + 1 - K - J
            XH = II / ( N + 1. )
            YH = J  / ( N + 1. )
            ZH = K  / ( N + 1. )
            CALL TRANP1(XH,YH,ZH,INDIC,XYZG,XYZREF)
            NUM1 = MAT(1,II,J,K)
            NUM2 = MAT(1,II+1,J,K-1)
            DIST = 0.
            DO 641 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  641       CONTINUE
            DIST1 = SQRT(DIST)
            DIST  = 0.
            NUM2 = MAT(1,II-1,J,K+1)
            DO 642 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  642       CONTINUE
            DIST1 = DIST1 + SQRT(DIST)
            DIST  = 0.
            NUM2 = MAT(1,II-1,J+1,K)
            DO 643 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  643       CONTINUE
            DIST1 = DIST1 + SQRT(DIST)
            DIST  = 0.
            NUM2 = MAT(1,II+1,J-1,K)
            DO 644 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  644       CONTINUE
            DIST1 = DIST1 + SQRT(DIST)
            DIST  = 0.
            NUM2 = MAT(1,II+1,J-1,K)
            DO 645 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  645       CONTINUE
            DIST1 = DIST1 + SQRT(DIST)
            DIST  = 0.
            NUM2 = MAT(1,II,J-1,K+1)
            DO 646 I=1,3
               DIST = DIST +  ( XYZG(I,NUM1) - XYZG(I,NUM2) )**2
  646       CONTINUE
            DIST1 = DIST1 + SQRT(DIST)
            OMEGJ = DIST1 / 6.
            DIST  = 0.
            DO 647 I=1,3
               DIST = DIST +  ( XYZREF(I) - XYZDRO(I) )**2
  647       CONTINUE
            DIST = SQRT( DIST )
            ALPHJ = 1. / ( DIST**BETA )
            ALPHA = ALPHA + OMEGJ * ALPHJ
            DO 648 I=1,3
            DEFO(I) = DEFO(I) + OMEGJ*ALPHJ*( XYZG(I,NUM1) - XYZREF(I) )
  648       CONTINUE
   64 CONTINUE
C     ------   POINT REEL   ------
      DO 2 I=1,3
         XYZG(I,NUMERO) = XYZDRO(I) + DEFO(I) / ALPHA
    2 CONTINUE
C
      IF ( IMPRE .LT. 0 ) THEN
         WRITE (IMPRIM,110) NUMERO,INDI,INDJ,INDK,(XYZG(K,NUMERO),K=1,3)
      END IF
      END
