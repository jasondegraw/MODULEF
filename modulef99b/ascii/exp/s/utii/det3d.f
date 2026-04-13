      DOUBLE PRECISION FUNCTION DET3D( DF )
C /UPDATE ADD NAME=DET3D,SSI=82121623
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                          FONCTION DET3D
C                          --------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DU DETERMINANT D UNE MATRICE 3 * 3
C -----
C
C PARAMETRE D ENTREE :
C --------------------
C DF     : MATRICE 3 * 3
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 PARIS ET INRIA   AOUT 1981
C ......................................................................
C ......................................................................
      DOUBLE PRECISION DF(3,3)
C
C     LE DETERMINANT
C     --------------
C
      DET3D = DF(1,1) * DF(2,2) * DF(3,3)
     +      + DF(3,1) * DF(1,2) * DF(2,3)
     +      + DF(2,1) * DF(3,2) * DF(1,3)
     +      - DF(3,1) * DF(2,2) * DF(1,3)
     +      - DF(2,1) * DF(1,2) * DF(3,3)
     +      - DF(1,1) * DF(3,2) * DF(2,3)
C
      END
