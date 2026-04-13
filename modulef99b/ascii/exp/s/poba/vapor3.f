      SUBROUTINE VAPOR3(NBPOLY,NPI,N1,N3,POLY,COORPO,DPX,DPY,DPZ,D2P,
     +                  VAPOLY,DAPOLY,D2POLY)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                        S.P. VAPOR3
C                      ---------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCULER LA VALEUR DES NBPOLY POLYNOMES A 3 VARIABLES AUX
C ----- NPI POINTS D INTEGRATION DE COORDONNEES COORPO
C
C PARAMETRES D ENTREE :
C ---------------------
C NBPOLY : NOMBRE DE POLYNOMES
C NPI    : NOMBRE DE POINTS DE L ESPACE REEL
C N1     : DEGRE + 1 DES POLYNOMES POLY
C N3     : N1 ** 3
C POLY   : POLY(I+1,J+1,K)  COEFFICIENT DE  X**I  Y**J  I,J=0,...,N1-1
C          DU K-EME POLYNOME
C COORPO : COORPO(I,J) I-EME COORDONNEE DU J-EME POINT
C
C TABLEAUX AUXILIAIRES :
C ----------------------
C DPX    : TABLEAU AUXILIAIRE DOUBLE PRECISION (N1,N1,N1)
C DPY    : TABLEAU AUXILIAIRE DOUBLE PRECISION (N1,N1,N1)
C DPZ    : TABLEAU AUXILIAIRE DOUBLE PRECISION (N1,N1,N1)
C D2P    : TABLEAU AUXILIAIRE DOUBLE PRECISION (N1,N1,N1)
C
C PARAMETRE RESULTAT :
C --------------------
C VAPOLY : VAPOLY(I,J) VALEUR DU I-EME POLYNOME AU J-EME POINT
C DAPOLY : DAPOLY(K,I,J) VALEUR DE LA DERIVEE K-EME DU I-EME POLYNOME AU
C                        J-EME POINT
C D2POLY : D2POLY(I,J) VALEUR DE LA DIFFERENTIELLE DU DEUXIEME ORDRE DU
C          POLYNOME AU J-EME POINT. LES SIX COMPOSANTES DE LA 
C          DIFFERENTIELLE SONT STOCKEES DANS L'ORDRE SUIVANT :
C          DXX, DXY, DYY, DXZ, DYZ, DZZ
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 PARIS ET INRIA   JANVIER 1981
C               REVU F. D'HENNEZEL MARS 1992
C ......................................................................
      DOUBLE PRECISION COORPO(3,NPI),VAPOLY(NBPOLY,NPI),
     +                 POLY(N3,NBPOLY),
     +                 DAPOLY(3,NBPOLY,NPI),D2POLY(6,NBPOLY,NPI),
     +                 DPX(*),DPY(*),DPZ(*),D2P(*),
     +                 X,Y,Z
C
            DO 12 I=1,NBPOLY
            CALL PN3DDE(1,N1,POLY(1,I),DPX)
            CALL PN3DDE(2,N1,POLY(1,I),DPY)
            CALL PN3DDE(3,N1,POLY(1,I),DPZ)
            NN = N1 * N1 * N1
            K1 = 1
            K2 = NN + 1
            K3 = 2*NN + 1
            K4 = 3*NN + 1
            K5 = 4*NN + 1
            K6 = 5*NN + 1
            CALL PN3LAP(N1,POLY(1,I),D2P(K1),D2P(K2),D2P(K3),D2P(K4),
     +                  D2P(K5),D2P(K6))
            DO 2 J=1,NPI
                 X = COORPO(1,J)
                 Y = COORPO(2,J)
                 Z = COORPO(3,J)
                 CALL PN3DVA(N1,POLY(1,I),X,Y,Z,VAPOLY(I,J))
                 CALL PN3DVA(N1,DPX,X,Y,Z,DAPOLY(1,I,J))
                 CALL PN3DVA(N1,DPY,X,Y,Z,DAPOLY(2,I,J))
                 CALL PN3DVA(N1,DPZ,X,Y,Z,DAPOLY(3,I,J))
                 CALL PN3DVA(N1,D2P(K1),X,Y,Z,D2POLY(1,I,J))
                 CALL PN3DVA(N1,D2P(K4),X,Y,Z,D2POLY(2,I,J))
                 CALL PN3DVA(N1,D2P(K2),X,Y,Z,D2POLY(3,I,J))
                 CALL PN3DVA(N1,D2P(K5),X,Y,Z,D2POLY(4,I,J))
                 CALL PN3DVA(N1,D2P(K6),X,Y,Z,D2POLY(5,I,J))
                 CALL PN3DVA(N1,D2P(K3),X,Y,Z,D2POLY(6,I,J))
    2            CONTINUE
   12       CONTINUE
C
      END
