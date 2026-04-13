      SUBROUTINE CAPLU2(NTDL,MAC4,MAC5,MAC7)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                     S.P. CAPLU2
C                     -----------
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL LE POINTEUR MAC7 ADRESSE DANS CA DU DERNIER
C ---   COEFFICIENT DE LA PARTIE TRIANGULAIRE INFERIEURE
C
C PARAMETRES D ENTREE :
C ---------------------
C MAC4,MAC5 : LES POINTEURS ASSOCIES
C
C PARAMETRE DE SORTIE :
C --------------------
C MAC7      : LE POINTEUR SUR LE DERNIER COEFFICIENT DE L
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : P.JOLY  LABORATOIRE D'ANALYSE NUMERIQUE  PARIS 6
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION MAC4(*),MAC7(NTDL),MAC5(*)
C
      K1=1
      DO 1 I=1,NTDL
      K2=MAC4(I+1)
      MAC7(I)=K1-1
      DO 2 K=K1,K2
      IF(MAC5(K).LT.I) THEN
      MAC7(I)=K
      ELSE
      GO TO 3
      END IF
2     CONTINUE
3     K1=K2+1
1     CONTINUE
C
      RETURN
      END
