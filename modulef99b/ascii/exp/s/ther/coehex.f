      SUBROUTINE COEHEX(XX,YY,ZZ,XK,AA,BB)
C **********************************************************************
C                       SP:COEHEX
C **********************************************************************
C BUT :
C ******
C CALCUL DE COEFFICIENTS DEPENDANTS DES COORDONNEES DE L HEXAEDRE
C COURANT POUR LA MATRICE DE RIGIDIDE DES ELEMENTS MIXTES
C TRIDIMENSIONNELS:HEXA M3H1, HEXA M3H2
C **********************************************************************
C PROGRAMMEUR: DUPUY J M,LAB:LAN189,PARIS,JANVIER 1981
C **********************************************************************
C ......................................................................
      DOUBLE PRECISION AA,BB,XK
      DIMENSION XX(*),YY(*),ZZ(*),AA(3, *),BB(3, *),XK(*)
C
      II=1
      DO1 I=1,4
               DO2 J=I,4
               AA(1,II)=XX(I)*XX(J)*XK(1)+YY(I)*YY(J)*XK(3)
     +         +ZZ(I)*ZZ(J)*XK(6)+(XX(I)*YY(J)+XX(J)*YY(I))*XK(2)
     +         +(XX(I)*ZZ(J)+XX(J)*ZZ(I))*XK(4)
     +         +(YY(I)*ZZ(J)+YY(J)*ZZ(I))*XK(5)
               II=II+1
    2          CONTINUE
    1 CONTINUE
C
      II=1
      DO3 I=5,8
               DO4 J=I,8
               AA(2,II)=XX(I)*XX(J)*XK(1)+YY(I)*YY(J)*XK(3)
     +         +ZZ(I)*ZZ(J)*XK(6)+(XX(I)*YY(J)+XX(J)*YY(I))*XK(2)
     +         +(XX(I)*ZZ(J)+XX(J)*ZZ(I))*XK(4)
     +         +(YY(I)*ZZ(J)+YY(J)*ZZ(I))*XK(5)
               II=II+1
    4          CONTINUE
    3 CONTINUE
C
      II=1
      DO5 I=9,12
               DO6 J=I,12
               AA(3,II)=XX(I)*XX(J)*XK(1)+YY(I)*YY(J)*XK(3)
     +         +ZZ(I)*ZZ(J)*XK(6)+(XX(I)*YY(J)+XX(J)*YY(I))*XK(2)
     +         +(XX(I)*ZZ(J)+XX(J)*ZZ(I))*XK(4)
     +         +(YY(I)*ZZ(J)+YY(J)*ZZ(I))*XK(5)
               II=II+1
    6          CONTINUE
    5 CONTINUE
C
      II=1
      DO7 I=1,4
               DO8 J=5,8
               BB(1,II)=XX(I)*XX(J)*XK(1)+YY(J)*YY(I)*XK(3)
     +         +ZZ(I)*ZZ(J)*XK(6)+(XX(I)*YY(J)+XX(J)*YY(I))*XK(2)
     +         +(XX(I)*ZZ(J)+XX(J)*ZZ(I))*XK(4)
     +         +(YY(I)*ZZ(J)+YY(J)*ZZ(I))*XK(5)
      II=II+1
    8          CONTINUE
    7 CONTINUE
C
      II=1
      DO9 I=1,4
               DO10 J=9,12
               BB(2,II)=XX(I)*XX(J)*XK(1)+YY(J)*YY(I)*XK(3)
     +         +ZZ(I)*ZZ(J)*XK(6)+(XX(I)*YY(J)+XX(J)*YY(I))*XK(2)
     +         +(XX(I)*ZZ(J)+XX(J)*ZZ(I))*XK(4)
     +         +(YY(I)*ZZ(J)+YY(J)*ZZ(I))*XK(5)
      II=II+1
   10          CONTINUE
    9 CONTINUE
C
      II=1
      DO11 I=5,8
               DO12 J=9,12
               BB(3,II)=XX(I)*XX(J)*XK(1)+YY(J)*YY(I)*XK(3)
     +         +ZZ(I)*ZZ(J)*XK(6)+(XX(I)*YY(J)+XX(J)*YY(I))*XK(2)
     +         +(XX(I)*ZZ(J)+XX(J)*ZZ(I))*XK(4)
     +         +(YY(I)*ZZ(J)+YY(J)*ZZ(I))*XK(5)
      II=II+1
   12          CONTINUE
   11 CONTINUE
      END
