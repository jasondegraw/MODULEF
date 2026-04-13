      SUBROUTINE  DZRPSI (M,COO4,PSI,IVEC,NONO,VIT)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C            ****************
C            * S. P. DZRPSI *
C            ****************
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C BUT :
C -----
C CALCULER LES DERIVEES DZPSI ET DRPSI EN EFFECUANT POUR CHAQUE NOEUD
C LA MOYENNE PONDEREE SUR LES TRIANGLES LE CONTENANT .
C
C PARAMETRES D'ENTREE :
C ---------------------
C
C M: SUPER-TABLEAU
C COO4: TAB. DES COORDONNEES (Z,R) DES NOEUDS
C PSI : TAB. DES VALEURS DE PSI AUX NOEUDS
C IVEC: TABLEAU AUXILIAIRE (CF. TANOVO)
C NONO: TABLEAU AUXILIAIRE (CF. TANOVO)
C
C PARAMETRES DE SORTIE :
C ----------------------
C
C VIT : TAB. DE LONGUEUR = 3*(NB DE NOEUDS CONTENANT) :
C       VIT(1,I)=-DRPSI(I) , VIT (2,I)=DZPSI(I) .
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PH. CAUSSIGNAC , EPFL , AVRIL 80 .
C ......................................................................
      DIMENSION M(*),COO4(*),PSI(*),VIT(3,*),IVEC(*),NONO(*)
      COMMON /XALER/ X(3),NOE,NOEB,BIDON(8)
      COMMON/ALMAIL/NY(5),IAMAI1,NZ(61)
C
C     LIRE POUR CHAQUE NOEUD LE LISTE DE SES VOISINS
C
      DO 1 I=1,NOE
      CALL LECTAS (I,M(IAMAI1),IVEC(1),M)
C
C     RECONSTITUER LES TRIANGLES CONTENANT LE NOEUD I (-1 SI LE NOEUD
C     N'EST PAS SUR LA FR.;CALCULER LA SOMME DES DERIVEES SUR CES TRIANG
C
      I2=IVEC(2)+1
      NONO(1)=I
      AR=0.
      AZ=0.
      ST=0.
      DO 2 J=3,I2
      NONO(2)=IVEC(J)
      NONO(3)=IVEC(J+1)
C
C     CALCULER LA DERIVEE DS LE TRIANGLE DE SOMMETS NONO(I),I=1,3
C
      CALL GRADZR (COO4(1),PSI(1),NONO(1),DZ,DR,S)
      AZ=AZ+DZ*S
      AR=AR+DR*S
    2 ST=ST+S
C
C     LE NOEUD I EST-IL SUR LA FRONTIERE ?
C
      IF (IVEC(1)) 4,3,4
    3 NONO(2)=IVEC(I2+1)
      NONO(3)=IVEC(3)
      CALL GRADZR (COO4(1),PSI(1),NONO(1),DZ,DR,S)
      AZ=AZ+DZ*S
      AR=AR+DR*S
      ST=ST+S
C
C     REMPLIR VIT(1,I),VIT(2,I)
C
    4 VIT(1,I)=-AR/ST
    1 VIT(2,I)=AZ/ST
      END
