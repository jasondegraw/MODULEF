      SUBROUTINE CADAGA(X,Y,IOPT,TDG)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCULE LES MATRICES TRANSPOSEE( [ D ] * [ A ] ) . AVEC :
C  ---                                        I*I     I*I
C        1-ER) I = 21 POUR LES ELEMENTS FINIS D'ARGYRIS DE PLAQUE (TRIA
C              ARGP) ET DE COQUE (TRIA ARGC)(CF. BERNADOU RAPPORT INRIA
C              301 (78)) .
C        2-EM) I = 15 POUR GANEV   (CF. BERNADOU RAPPORT A PARAITRE(84)
C              ELEMENT DE COQUE (TRIA ARGA)
C   (ARGYRIS COQUE ET PLAQUE)
C   ( GANEV  COQUE          )
C  PARAMETRES D ENTREE  :
C  -------------------
C   X  ; Y  : TABLEAUX DES COORDONNEES DES 3 SOMMETS DE L ELEMENT
C  PARAMETRES DE SORTIE : ( SI IOPT = 2 )
C  --------------------
C   SI IOPT = 1 CALCUL DU 1-ER ( TRIA_ARGP , TRIA_ARGC ). ARGYRIS
C   SI IOPT = 2 CALCUL DU 1-ER ET DU 2-EM ( TRIA_ARGA ) . ARGYRIS-GANEV
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGAMMEUR  : A. HASSIM INRIA JANVIER 1984
C ....................................................................
      DOUBLE PRECISION TDA,TDG(15,15),ALONG(3),CIAI,AN(3),S,ETA(3),
     +                 ETAM(3),ETAP(3),XCAI,YCAI,BG,X21,X12,X31,X13,
     +                 X32,X23,Y21,Y12,Y31,Y13,Y32,Y23
      DIMENSION X(3),Y(3),IA(3),IC(3)
      COMMON/THELA0/IF1(4),X21,X31,Y21,Y31,IF2(2),BG(2,3),TDA(21,21),
     +              NWW(116)
      DATA IA/2,3,1/
      DATA IC/3,1,2/
C
C  CALCULS COMMUNS A ARGYRIS ET GANAEV
C  -------
      DO 1 I = 1,3
          I1       = IA(I)
          I3       = IC(I)
C           (  X32  X13  X21 )
C  [ BG ]   (                )
C      2*3  (  Y32  Y13  Y21 )
          BG(1,I)  = X(I3) - X(I1)
          BG(2,I)  = Y(I3) - Y(I1)
C  CALCUL DE L1**2,L2**2,L3**2 CONFORMEMENT A (1.3.3-BERNADOU)
          ALONG(I) = BG(1,I)**2+BG(2,I)**2
    1 CONTINUE
      DO 2 I = 1,3
          I1       = IA(I)
          I3       = IC(I)
C  CALCUL DE ETA(I) CONFORMEMENT A (1.3.2-BERNADOU)
          ETA(I) = ( ALONG(I3) - ALONG(I1) ) / ALONG(I)
C  CALCUL DE XCAI , YCAI (CF. 1.4.6-BERNADOU)
      ETAM(I) = .5D0 * ( 1.D0 - ETA(I) )
      ETAP(I) = .5D0 * ( 1.D0 + ETA(I) )
      XCAI = DBLE(X(I)) - ETAM(I) * DBLE(X(I1)) - ETAP(I) * DBLE(X(I3))
      YCAI = DBLE(Y(I)) - ETAM(I) * DBLE(Y(I1)) - ETAP(I) * DBLE(Y(I3))
C  CALCUL DE CIAI (CF. 1.4.14-BERNADOU)
      CIAI = DSQRT(XCAI**2+YCAI**2)
CC      XAIC = -XCAI
CC      IF(ABS(XAIC).LT.1.E-05) XAIC = 0.
      IF(ABS(XCAI).LT.1.E-05) XCAI = 0.
CC      YAIC = -YCAI
C  CALCUL DE AN(1) , AN(2) , AN(3) (CF 1.4-13 BERNADOU).
CC      AN(I) = ISIGNO(XAIC,YAIC,0)*CIAI
      XX = XCAI
      YY = YCAI
      ZZ = 0.
      AN(I) = ISIGNO(XX,YY,ZZ)*CIAI
    2 CONTINUE
      X12 = - X21
      Y12 = - Y21
      X13 = - X31
      Y13 = - Y31
      X32 = BG(1,1)
      X23 = - X32
      Y32 = BG(2,1)
      Y23 = - Y32
C
C  CALCUL DU 1-ER : ARGYRIS
C  ------------------------
C  TRANSPOSEE( [ D ] * [ A ] ) (CF. BERNADOU RAPPORT INRIA 301 (78)
C                21*21   21*21
C  PERMUTATION DES LIGNES DE [ D ] : [ DLLC ] = [ DLGL ]*[ D ] POUR
C  AVOIR UN RANGEMENT DES DEGREES DE LIBERTES GLOBAUX [ DLGL ] MODULEF.
C  C.A.D  : 1 7 13 2 3 8 9 14 15 4 5 6 10 11 12 16 17 18 20 21 19
C
      CALL AZEROD(21,21,1,TDA)
      TDA( 1, 1) = 1.D0
      TDA( 4, 1) = 5.D0
      TDA( 5, 1) = 5.D0
      TDA(10, 1) = 10.D0
      TDA(11, 1) = 10.D0
      TDA(16, 1) = 20.D0
      TDA(20, 1) = 15.D0 * ( 1.D0 + ETA(2) )
      TDA(21, 1) = 15.D0 * ( 1.D0 - ETA(3) )
      TDA( 4, 2) = X31
      TDA( 5, 2) = X21
      TDA(10, 2) = 4.D0 * X31
      TDA(11, 2) = 4.D0 * X21
      TDA(16, 2) = 4.D0 * ( X31 + X21 )
      TDA(20, 2) = ( 8.5D0 + 3.5D0 * ETA(2) ) * X31  - 5.D0 * X21
      TDA(21, 2) = - 5.D0 * X31 + ( 8.5D0 - 3.5D0 * ETA(3) ) * X21
      TDA( 4, 3) = Y31
      TDA( 5, 3) = Y21
      TDA(10, 3) = 4.D0 * Y31
      TDA(11, 3) = 4.D0 * Y21
      TDA(16, 3) = 4.D0 * ( Y31 + Y21 )
      TDA(20, 3) = ( 8.5D0 + 3.5D0 * ETA(2) ) * Y31  - 5.D0 * Y21
      TDA(21, 3) = - 5.D0 * Y31 + ( 8.5D0 - 3.5D0 * ETA(3) ) * Y21
      TDA(10, 4) = .5D0 * X31 * X31
      TDA(11, 4) = .5D0 * X12 * X12
      TDA(16, 4) = .5D0 * ( X31 * X31 + X12 * X12 - X23 * X23 )
      TDA(20, 4) = (.75D0 + .25D0 * ETA(2)) * X31 * X31
     +             -.5D0 * ( X12 * X12 - X23 * X23 )
      TDA(21, 4) = (.75D0 - .25D0 * ETA(3)) * X12 * X12
     +           -.5D0 * ( X31 * X31 - X23 * X23 )
      TDA(10, 5) = .5D0 * Y31 * Y31
      TDA(11, 5) = .5D0 * Y12 * Y12
      TDA(16, 5) = .5D0 * ( Y31 * Y31 + Y12 * Y12 - Y23 * Y23 )
      TDA(20, 5) = (.75D0 + .25D0 * ETA(2)) * Y31 * Y31
     +             -.5D0 * ( Y12 * Y12 - Y23 * Y23 )
      TDA(21, 5) = (.75D0 - .25D0 * ETA(3)) * Y12 * Y12
     +             -.5D0 * ( Y31 * Y31 - Y23 * Y23 )
      TDA(10, 6) =  X31 * Y31
      TDA(11, 6) =  X12 * Y12
      TDA(16, 6) =  X31 * Y31 + X12 * Y12 - X23 * Y23
      TDA(20, 6) = (1.5D0 + .5D0*ETA(2)) * X31*Y31 - X12*Y12 + X23*Y23
      TDA(21, 6) = (1.5D0 - .5D0*ETA(3)) * X12*Y12 - X31*Y31 + X23*Y23
      TDA( 2, 7) = 1.D0
      TDA( 6, 7) = 5.D0
      TDA( 7, 7) = 5.D0
      TDA(12, 7) = 10.D0
      TDA(13, 7) = 10.D0
      TDA(17, 7) = 20.D0
      TDA(19, 7) = 15.D0 * ( 1.D0 - ETA(1) )
      TDA(21, 7) = 15.D0 * ( 1.D0 + ETA(3) )
      TDA( 6, 8) = X12
      TDA( 7, 8) = X32
      TDA(12, 8) = 4.D0 * X12
      TDA(13, 8) = 4.D0 * X32
      TDA(17, 8) = 4.D0 * ( X12 + X32 )
      TDA(19, 8) = ( 8.5D0 - 3.5D0 * ETA(1) ) * X32  - 5.D0 * X12
      TDA(21, 8) = ( 8.5D0 + 3.5D0 * ETA(3) ) * X12  - 5.D0 * X32
      TDA( 6, 9) = Y12
      TDA( 7, 9) = Y32
      TDA(12, 9) = 4.D0 * Y12
      TDA(13, 9) = 4.D0 * Y32
      TDA(17, 9) = 4.D0 * ( Y12 + Y32 )
      TDA(19, 9) = ( 8.5D0 - 3.5D0 * ETA(1) ) * Y32  - 5.D0 * Y12
      TDA(21, 9) = ( 8.5D0 + 3.5D0 * ETA(3) ) * Y12  - 5.D0 * Y32
      TDA(12,10) = .5D0 * X12 * X12
      TDA(13,10) = .5D0 * X23 * X23
      TDA(17,10) = .5D0 * ( X12 * X12 + X23 * X23 - X31 * X31 )
      TDA(19,10) = (.75D0 - .25D0 * ETA(1)) * X23 * X23
     +             -.5D0 * ( X12 * X12 - X31 * X31 )
      TDA(21,10) = (.75D0 + .25D0 * ETA(3)) * X12 * X12
     +             -.5D0 * ( X23 * X23 - X31 * X31 )
      TDA(12,11) = .5D0 * Y12 * Y12
      TDA(13,11) = .5D0 * Y23 * Y23
      TDA(17,11) = .5D0 * ( Y12 * Y12 + Y23 * Y23 - Y31 * Y31 )
      TDA(19,11) = (.75D0 - .25D0 * ETA(1)) * Y23 * Y23
     +             -.5D0 * ( Y12 * Y12 - Y31 * Y31 )
      TDA(21,11) = (.75D0 + .25D0 * ETA(3)) * Y12 * Y12
     +             -.5D0 * ( Y23 * Y23 - Y31 * Y31 )
      TDA(12,12) =  X12 * Y12
      TDA(13,12) =  X23 * Y23
      TDA(17,12) =  X12 * Y12 + X23 * Y23 - X31 * Y31
      TDA(19,12) = (1.5D0 - .5D0 * ETA(1)) * X23 * Y23
     +             - X12 * Y12 + X31 * Y31
      TDA(21,12) = (1.5D0 + .5D0 * ETA(3)) * X12 * Y12
     +             - X23 * Y23 + X31 * Y31
      TDA( 3,13) = 1.D0
      TDA( 8,13) = 5.D0
      TDA( 9,13) = 5.D0
      TDA(14,13) = 10.D0
      TDA(15,13) = 10.D0
      TDA(18,13) = 20.D0
      TDA(19,13) = 15.D0 * ( 1.D0 + ETA(1) )
      TDA(20,13) = 15.D0 * ( 1.D0 - ETA(2) )
      TDA( 8,14) = X23
      TDA( 9,14) = X13
      TDA(14,14) = 4.D0 * X23
      TDA(15,14) = 4.D0 * X13
      TDA(18,14) = 4.D0 * ( X23 + X13 )
      TDA(19,14) = ( 8.5D0 + 3.5D0 * ETA(1) ) * X23  - 5.D0 * X13
      TDA(20,14) = ( 8.5D0 - 3.5D0 * ETA(2) ) * X13  - 5.D0 * X23
      TDA( 8,15) = Y23
      TDA( 9,15) = Y13
      TDA(14,15) = 4.D0 * Y23
      TDA(15,15) = 4.D0 * Y13
      TDA(18,15) = 4.D0 * ( Y23 + Y13 )
      TDA(19,15) = ( 8.5D0 + 3.5D0 * ETA(1) ) * Y23  - 5.D0 * Y13
      TDA(20,15) = ( 8.5D0 - 3.5D0 * ETA(2) ) * Y13  - 5.D0 * Y23
      TDA(14,16) = .5D0 * X23 * X23
      TDA(15,16) = .5D0 * X31 * X31
      TDA(18,16) = .5D0 * ( X23 * X23 + X31 * X31 - X12 * X12 )
      TDA(19,16) = (.75D0 + .25D0 * ETA(1)) * X23 * X23
     +             -.5D0 * ( X31 * X31 - X12 * X12 )
      TDA(20,16) = (.75D0 - .25D0 * ETA(2)) * X31 * X31
     +             -.5D0 * ( X23 * X23 - X12 * X12 )
      TDA(14,17) = .5D0 * Y23 * Y23
      TDA(15,17) = .5D0 * Y31 * Y31
      TDA(18,17) = .5D0 * ( Y23 * Y23 + Y31 * Y31 - Y12 * Y12 )
      TDA(19,17) = (.75D0 + .25D0 * ETA(1)) * Y23 * Y23
     +             -.5D0 * ( Y31 * Y31 - Y12 * Y12 )
      TDA(20,17) = (.75D0 - .25D0 * ETA(2)) * Y31 * Y31
     +             -.5D0 * ( Y23 * Y23 - Y12 * Y12 )
      TDA(14,18) =  X23 * Y23
      TDA(15,18) =  X31 * Y31
      TDA(18,18) =  X23 * Y23 + X31 * Y31 - X12 * Y12
      TDA(19,18) = (1.5D0 + .5D0 * ETA(1)) * X23 * Y23
     +             - X31 * Y31 + X12 * Y12
      TDA(20,18) = (1.5D0 - .5D0 * ETA(2)) * X31 * Y31
     +             - X23 * Y23 + X12 * Y12
      TDA(21,19) = 16.D0 * AN(3)
      TDA(19,20) = 16.D0 * AN(1)
      TDA(20,21) = 16.D0 * AN(2)
C
      IF ( IOPT .EQ. 2) THEN
C
C  CALCUL DU 2-EM : GANEV
C  ----------------------
C  TRANSPOSEE( [ D ] * [ A ] ) (CF. BERNADOU A PARAITRE)
C                15*15   15*15
C  PERMUTATION DES LIGNES DE [ D ] : [ DLLC ] = [ DLGL ]*[ D ] POUR
C  AVOIR UN RANGEMENT DES DEGREES DE LIBERTES GLOBAUX [ DLGL ] MODULEF.
C  C.A.D POUR GANEV : 1 4 7 2 3 5 6 8 9 12 14 10 13 15 11
C
      CALL AZEROD(15,15,1,TDG)
      TDG( 1, 1) = 1.D0
      TDG( 4, 1) = 4.D0
      TDG( 5, 1) = 4.D0
      TDG(11, 1) = - 5.D0
      TDG(12, 1) = - 5.D0
      TDG(13, 1) = - 3.D0 * ( ETA(3) - ETA(2) ) - 4.D0
      TDG(14, 1) = - 3.D0 * ( ETA(3) + ETA(2) )
      TDG(15, 1) =   3.D0 * ( ETA(3) + ETA(2) )
      TDG( 4, 2) = X31
      TDG( 5, 2) = X21
      TDG(11, 2) = - X31
      TDG(12, 2) = - X21
      TDG(13, 2) = - X31 * ETAM(2) - X21 * ETAP(3)
      TDG(14, 2) = - X31 * ETAP(2) + X21 * ETAM(3)
      TDG(15, 2) =   X31 * ETAP(2) - X21 * ETAM(3)
      TDG( 4, 3) = Y31
      TDG( 5, 3) = Y21
      TDG(11, 3) = - Y31
      TDG(12, 3) = - Y21
      TDG(13, 3) = - Y31 * ETAM(2) - Y21 * ETAP(3)
      TDG(14, 3) = - Y31 * ETAP(2) + Y21 * ETAM(3)
      TDG(15, 3) =   Y31 * ETAP(2) - Y21 * ETAM(3)
      TDG( 2, 4) = 1.D0
      TDG( 6, 4) = 4.D0
      TDG( 7, 4) = 4.D0
      TDG(10, 4) = - 5.D0
      TDG(12, 4) = - 5.D0
      TDG(13, 4) =   3.D0 * ( ETA(3) + ETA(1) )
      TDG(14, 4) = - 3.D0 * ( ETA(1) - ETA(3) ) - 4.D0
      TDG(15, 4) = - 3.D0 * ( ETA(3) + ETA(1) )
      TDG( 6, 5) = X12
      TDG( 7, 5) = X32
      TDG(10, 5) = - X32
      TDG(12, 5) = - X12
      TDG(13, 5) =   X12 * ETAP(3) - X32 * ETAM(1)
      TDG(14, 5) = - X12 * ETAM(3) - X32 * ETAP(1)
      TDG(15, 5) = - X12 * ETAP(3) + X32 * ETAM(1)
      TDG( 6, 6) = Y12
      TDG( 7, 6) = Y32
      TDG(10, 6) = - Y32
      TDG(12, 6) = - Y12
      TDG(13, 6) =   Y12 * ETAP(3) - Y32 * ETAM(1)
      TDG(14, 6) = - Y12 * ETAM(3) - Y32 * ETAP(1)
      TDG(15, 6) = - Y12 * ETAP(3) + Y32 * ETAM(1)
      TDG( 3, 7) = 1.D0
      TDG( 8, 7) = 4.D0
      TDG( 9, 7) = 4.D0
      TDG(10, 7) = - 5.D0
      TDG(11, 7) = - 5.D0
      TDG(13, 7) = - 3.D0 * ( ETA(2) + ETA(1) )
      TDG(14, 7) =   3.D0 * ( ETA(2) + ETA(1) )
      TDG(15, 7) = - 3.D0 * ( ETA(2) - ETA(1) ) -4.D0
      TDG( 8, 8) = X23
      TDG( 9, 8) = X13
      TDG(10, 8) = - X23
      TDG(11, 8) = - X13
      TDG(13, 8) = - X23 * ETAP(1) + X13 * ETAM(2)
      TDG(14, 8) =   X23 * ETAP(1) - X13 * ETAM(2)
      TDG(15, 8) = - X23 * ETAM(1) - X13 * ETAP(2)
      TDG( 8, 9) = Y23
      TDG( 9, 9) = Y13
      TDG(10, 9) = - Y23
      TDG(11, 9) = - Y13
      TDG(13, 9) = - Y23 * ETAP(1) + Y13 * ETAM(2)
      TDG(14, 9) =   Y23 * ETAP(1) - Y13 * ETAM(2)
      TDG(15, 9) = - Y23 * ETAM(1) - Y13 * ETAP(2)
      TDG(12,10) =   16.D0
      TDG(13,10) =   16.D0
      TDG(14,10) =   16.D0
      TDG(15,10) = - 16.D0
      TDG(13,11) =   4.D0 * AN(3)
      TDG(14,11) =   4.D0 * AN(3)
      TDG(15,11) = - 4.D0 * AN(3)
      TDG(10,12) =   16.D0
      TDG(13,12) = - 16.D0
      TDG(14,12) =   16.D0
      TDG(15,12) =   16.D0
      TDG(13,13) = - 4.D0 * AN(1)
      TDG(14,13) =   4.D0 * AN(1)
      TDG(15,13) =   4.D0 * AN(1)
      TDG(11,14) =   16.D0
      TDG(13,14) =   16.D0
      TDG(14,14) = - 16.D0
      TDG(15,14) =   16.D0
      TDG(13,15) =   4.D0 * AN(2)
      TDG(14,15) = - 4.D0 * AN(2)
      TDG(15,15) =   4.D0 * AN(2)
      END IF
      END
