      FUNCTION IARE(K1,K2)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  F  IARE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     FONCTION REFERENCANT LES ARETES FRONTIERE
C     K1,K2 SONT LES NUMEROS DE REFERENCES DES EXTREMITES DE L ARETE
C     SP PARTICULIER A LA STRUCTURE DU MAILLAGE
C     TOPOLOGIE EQUIVALENTE A UN CUBE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C PROGRAMMEURS: HECHT.F MARROCCO.A   INRIA SEPT 83
C
C ......................................................................
      INTEGER ID(3,27),IDN(27),IC(3)
C     ELEMEMT + 6 FACES
      DATA ID /0,0,0 ,-1,0,0 ,1,0,0, 0,-1,0 ,0,1,0 ,0,0,-1, 0,0,1,
C         6 PREMIERES ARETES
     + -1,-1,0 ,1,-1,0, 1,1,0, -1,1,0 ,0,-1,-1, 1,0,-1,
C         6 ARETES SUIVANTES
     + 0,1,-1  ,-1,0,-1, 0,-1,1, 1,0,1, 0,1,1, -1,0,1,
C         8  POINTS
     + -1,-1,-1,   1,-1,-1,   1,1,-1,   -1,1,-1,
     + -1,-1, 1,   1,-1, 1,   1,1, 1,   -1,1, 1/
      DATA IDN /19,11,20, 14, 5,12, 22,13,21,
     +           7, 3, 8,  1, 0, 2, 10, 4, 9,
     +          23,15,24, 18, 6,16, 26,17,25 /
       DO 10 I=1,3
   10   IC(I)=(ID(I,K1+1)+ID(I,K2+1))/2
      IARE=IDN(IC(1)+2 + (IC(2)+1)*3 + (IC(3)+1)*9)
      END
