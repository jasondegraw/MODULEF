      FUNCTION IFAC(I1,I2,I3,I4,IPOIN,INDIK)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  F  IFAC
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     FONCTION REFERENCANT LES FACES FRONTIERE
C     I1,I2,I3,I4  SONT LES NUMEROS DES POINTS
C     IPOIN EST LE NOMBRE DE POINTS DE LA FACE ( 3 OU 4)
C     INDIK TABLEAU DONNANT  NUMERO DE REFERENCE DE CHAQUE POINT
C     SP PARTICULIER A LA STRUCTURE DU MAILLAGE
C     TOPOLOGIE EQUIVALENTE A UN CUBE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C PROGRAMMEURS: HECHT.F MARROCCO.A       INRIA  SEPT 83
C
C ......................................................................
      DIMENSION INDIK(*)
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
C
C TRAITEMENT DES FACES
C ---------------------
      K1=INDIK(I1)
      K2=INDIK(I2)
      K3=INDIK(I3)
      K4=0
      IF(IPOIN.EQ.4) K4=INDIK(I4)
      DO 5 I=1,3
      IC(I)=(ID(I,K1+1)+ID(I,K2+1)+ID(I,K3+1)+ID(I,K4+1))/IPOIN
    5 CONTINUE
      IFAC=IDN(IC(1)+2 +(IC(2)+1)*3 +(IC(3)+1)*9)
      END
