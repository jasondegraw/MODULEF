      SUBROUTINE VAPOR2(NBPOLY,NPI,N1,POLY,COORPO,DPX,DPY,VAPOLY,DAPOLY)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                        S.P. VAPOR2
C                      ---------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCULER LA VALEUR DES NBPOLY POLYNOMES A 2 VARIABLES AUX
C ----- NPI POINTS D INTEGRATION DE COORDONNEES COORPO
C
C PARAMETRES D ENTREE :
C ---------------------
C NBPOLY : NOMBRE DE POLYNOMES
C NPI    : NOMBRE DE POINTS DE L ESPACE REEL
C N1     : DEGRE + 1 DES POLYNOMES POLY
C POLY   : POLY(I+1,J+1,K)  COEFFICIENT DE  X**I  Y**J  I,J=0,...,N1-1
C          DU K-EME POLYNOME
C COORPO : COORPO(I,J) I-EME COORDONNEE DU J-EME POINT
C
C TABLEAUX AUXILIAIRES :
C ----------------------
C DPX    : TABLEAU AUXILIAIRE DOUBLE PRECISION (N1,N1)
C DPY    : TABLEAU AUXILIAIRE DOUBLE PRECISION (N1,N1)
C
C PARAMETRE RESULTAT :
C --------------------
C VAPOLY : VAPOLY(I,J) VALEUR DU I-EME POLYNOME AU J-EME POINT
C DAPOLY : DAPOLY(K,I,J) VALEUR DE LA DERIVEE K-EME DU I-EME POLYNOME AU
C                        J-EME POINT
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 PARIS ET INRIA   JANVIER 1981
C ......................................................................
      DOUBLE PRECISION COORPO(2,NPI),VAPOLY(NBPOLY,NPI),
     +                 POLY(N1,N1,NBPOLY),
     +                 DAPOLY(2,NBPOLY,NPI),DPX(*),DPY(*),
     +                 X,Y
C
            DO 12 I=1,NBPOLY
            CALL PN2DDE(1,N1,POLY(1,1,I),DPX)
            CALL PN2DDE(2,N1,POLY(1,1,I),DPY)
                 DO 2 J=1,NPI
                 X = COORPO(1,J)
                 Y = COORPO(2,J)
                 CALL PN2DVA(N1,POLY(1,1,I),X,Y,VAPOLY(I,J))
                 CALL PN2DVA(N1,DPX,X,Y,DAPOLY(1,I,J))
                 CALL PN2DVA(N1,DPY,X,Y,DAPOLY(2,I,J))
    2            CONTINUE
   12       CONTINUE
C
      END
