      SUBROUTINE AKHH2(NOE,PERMU,PERMU1,IVN,LABA,KVN,KVN1)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : PRESERVER LES PERNU RELATIF AU PLUS PETIT PROFIL
C  ---   OU A LA PLUS PETITE LARGEUR DE BANDE .
C  PARAMETRES D'ENTREE  :
C                            NOE,PERMU,PERMU1,KVN,KVN1 .
C                            LABA = NOUVELLE VALEUR DU PROFIL .
C                            IVN(MOD) = ANCIENNE VALEUR DU PROFIL .
C  PARAMETRES DE SORTIE :
C                            PERMU , PERMU1 , KVN , KVN1 .
C  REMARQUES  :     SI LE NOUVEAU PROFIL EST MEILLEUR  , LES TABLEAUX
C                   FINAUX PER1 (=PERMU) ET PER2 (=PERMU1) , SONT
C                   REINITIALISES .
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : NGAMBY LEOPOLD ROGER ,LABO.ANA-NUMERIQUE PARIS 6
C  ...................................................................
      INTEGER PERMU,PERMU1,NOE,IVN,LABA,KVN,KVN1
      DIMENSION PERMU(*),PERMU1(*),IVN(*),KVN(*),KVN1(*)
      COMMON /AKHHCM/ MOD,NPRO,NLARG
      IF(LABA.GT.IVN(MOD))GO TO 2
      DO 1 I=1,NOE
      PERMU(I)=KVN(I)
      PERMU1(I)=KVN1(I)
    1 CONTINUE
      MOD=MOD+1
      IF(MOD.LE.4) GO TO 3
      MOD=4
      IVN(1)=IVN(2)
      IVN(2)=IVN(3)
      IVN(3)=IVN(4)
    3 IVN(MOD)=LABA
      GO TO 5
    2 DO 4 J=1,NOE
      KVN(J)=PERMU(J)
      KVN1(J)=PERMU1(J)
    4 CONTINUE
    5 RETURN
      END
