      SUBROUTINE INTE16(COORBA,POIDS,I)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT   : SCHEMA D INTEGRATION EXACT POUR LES POLYNOMES DE DEGRE 8
C ---     (ARGYRIS_COQUE)
C PARAMETRES D ENTREE  :
C -------------------
C  I       : NUMERO DU NOEUD D INTEGRATION
C PARAMETRES DE SORTIE  : REMPLIR LE COMMON GEODIF.
C --------------------
C COORBA  : TABLEAU COORBA(3). COORDONNEES BARYCENTRIQUES DU I-EM POINT
C           D INTEGRATION NUMERIQUE.
C POIDS   : TABLEAU POIDS DU I-EME POINT D INTEGRATION
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGAMMEUR  : A. HASSIM INRIA SEPTEMBRE 1982.
C ....................................................................
      DOUBLE PRECISION COORBA(3),POIDS,AL1(5),AL2(5),AMAS(5),AM(3),AN
      DIMENSION IA(3,3),IB(6)
      DATA AL1 / 3.333333333333333 D-1 , 8.141482341455413 D-2 ,
     +           8.989055433659379 D-1 , 6.588613844964797 D-1 ,
     +           8.394777409957211 D-3 /
      DATA AL2 / 3.333333333333333 D-1 , 4.592925882927229 D-1 ,
     +           5.054722831703103 D-2 , 1.705693077517601 D-1 ,
     +           7.284923929554041 D-1 /
      DATA AMAS/ 1.443156076777862 D-1 , 9.509163426728500 D-2 ,
     +           3.245849762319813 D-2 , 1.032173705347184 D-1 ,
     +           2.723031417443490 D-2 /
      DATA IA/1,2,3,2,3,1,3,1,2/
      DATA IB/2,3,4,5,5,1/
C
      I2     = MOD(I-1,3) + 1
      I3     = (I-1)/3 + 1
      I4     = IB(I3)
      AM(1)  = AL1(I4)
      AM(2)  = AL2(I4)
      AM(3)  = 1.D0 - AM(1) - AM(2)
      IF(I3.NE.5) GO TO 10
      AN     = AM(1)
      AM(1)  = AM(2)
      AM(2)  = AN
   10 CONTINUE
      DO 1 J      = 1,3
      I1          = IA(I2,J)
      COORBA(J)   = AM(I1)
    1 CONTINUE
      POIDS       = AMAS(I4)
      END
