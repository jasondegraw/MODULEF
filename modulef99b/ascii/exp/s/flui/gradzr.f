      SUBROUTINE  GRADZR (COO4,B4,NONO,DZ,DR,S)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C                   ****************
C                   * S. P. GRADZR *
C                   ****************
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C BUT :
C -----
C
C CALCULER LA DERIVEE DE LA FONCTION PSI SUR LE TRIANGLE DE SOMMETS
C NONO(I) , I=1,2,3 ET L'AIRE DE CE TRIANGLE .
C
C PARAMETRES D'ENTREE :
C ---------------------
C
C COO4: TABLEAU 'COO4' DE LA SDE COOR
C B4: TABLEAU 'B4' DE LA SD B DE NIVEAU 2
C NONO: TABLEAU AUX. CONTENANT LES NOS DES SOMMETS DU TRIANGLE
C
C PARAMETRES DE SORTIE :
C ----------------------
C
C DZ: VALEUR DE LA DERIVEE PAR RAPPORT A Z
C DR: VALEUR DE LA DERIVEE PAR RAPPORT A R
C S : AIRE DU TRIANGLE
C
C REMARQUES :
C -----------
C
C -LES TABLEAUX COO4 ET B4 DOIVENT ETRE EN ENTIER EN MC
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PH. CAUSSIGNAC , EPFL , SEPTEMBRE 80 .
C ......................................................................
      DIMENSION COO4(*),B4(*),NONO(*)
      V1=B4(NONO(1))
      V2=B4(NONO(2))
      V3=B4(NONO(3))
      Z1=COO4(2*NONO(1)-1)
      Z2=COO4(2*NONO(2)-1)
      Z3=COO4(2*NONO(3)-1)
      R1=COO4(2*NONO(1))
      R2=COO4(2*NONO(2))
      R3=COO4(2*NONO(3))
      D=Z1*(R2-R3)+Z2*(R3-R1)+Z3*(R1-R2)
      S=ABS(D)/2.
      DZ=(V1*(R2-R3)+V2*(R3-R1)+V3*(R1-R2))/D
      DR=(V1*(Z3-Z2)+V2*(Z1-Z3)+V3*(Z2-Z1))/D
      END
