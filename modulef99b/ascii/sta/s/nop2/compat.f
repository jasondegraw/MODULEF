      SUBROUTINE COMPAT(NP,NP1,LDEP,NEVE,IND,NDEP,NVOI,IFRO)
C  **********************************************************
C        SUBROUTINE COMPAT
C        -----------------
C  **********************************************************
C
C  BUT  : CONSTRUIRE LES TABLEAUX IND, NDEP NECESSAIRES DANS
C  ---    LE SOUSPROGRAM TAV1.
C         SOIT NP1 LE NOMBRE DE SOMMETS INTERNES(= PAS SOUSMIS
C         A DES CONDITIONS LIMITES):
C         IND(I)=J => LE I-EME SOMMET INTERNE (I=1,NP1) EST LE
C                     J-EME SOMMET DU MAILLAGE (J=1,NP)
C         NDEP(I) (I=1,LDEP)  CONTIENT, POUR CHAQUE SOMMET
C         INTERNE, LA LISTE DE SES VOISINS.
C
C  EN ENTREE
C  ---------
C  NP     : NOMBRE DE SOMMETS
C  NP1    : NOMBRE DE SOMMETS INTERNES
C  LDEP   : LONGUEUR DU TABLEAU NDEP
C  NEVE   : CF. S.P. TAV1
C  NVOI   : CF. S.P. TAV2
C  IFRO   : CF. S.P. APFRO
C
C  EN SORTIE
C  ---------
C  LES TABLEAUX IND, NDEP
C
C  **********************************************************
C  PROGRAMMEURS : L.D.MARINI - P.PIETRA
C                 IAN-CNR, PAVIA,  DECEMBRE 1983
C  **********************************************************
      DIMENSION NEVE(*),IND(*),NDEP(*),IFRO(*),NVOI(*)
      DO 1 I=1,LDEP
    1 NDEP(I)=0
      DO 2 I=1,NP1
    2 IND(I)=0
      IN=0
      J1=1
      J2=0
      IA=0
      DO 5 I=1,NP
      NEL=NEVE(I+1)-NEVE(I)
      NF=IFRO(I)
      IF(NF.NE.0) GO TO 5
      J2=J2+NEL
      K=0
      DO 3 J=J1,J2
      K=K+1
    3 NDEP(J)=NVOI(IA+K)
      IN=IN+1
      IND(IN)=I
      J1=J2+1
    5 IA=IA+NEL
      END
