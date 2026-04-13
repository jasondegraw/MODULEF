      SUBROUTINE CALPN4(NTDL,MAC4,MAC5,MAC7)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                     S.P. CALPN4
C                     -----------
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCULE LES TABLEAUX MAC4 ET MAC5
C ---   DANS LE CAS D'UNE STRUCTURE AMAT SYMETRIQUE
C
C PARAMETRES D ENTREE :
C ---------------------
C NTDL           : LE NOMBRE TOTAL D'INCONNUES
C MAC4,MAC5,MAC7 : LES POINTEURS ASSOCIES
C
C PARAMETRE DE SORTIE :
C --------------------
C MAC4,MAC5      : LES POINTEURS ASSOCIES
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : P.JOLY  LABORATOIRE D'ANALYSE NUMERIQUE  PARIS 6
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION MAC4(NTDL+1),MAC5(*),MAC7(NTDL)
C
      LMAC5=0
      K1=1
      DO 1 I=1,NTDL
         K2=MAC7(I)
         DO 2 K=K1,K2
            LMAC5=LMAC5+1
            MAC5(LMAC5)=MAC5(K)
2        CONTINUE
         LMAC5=LMAC5+1
         MAC5(LMAC5)=I
         K1=MAC4(I+1)+1
         MAC4(I+1)=LMAC5
1     CONTINUE
C
      RETURN
      END
