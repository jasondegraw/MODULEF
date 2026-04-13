      SUBROUTINE DGRA2R(NTDL,MAC4,MAC5,CA,MAC7,R,Z)
C++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                    S.P. DGRA2R
C                    ----------
C++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CE SP DESCEND LE SYSTEME TRIANGULAIRE INFERIEUR:
C -----                     (( L CA )) (Z) = (R)
C       REMONTE LE SYSTEME TRIANGULAIRE SUPERIEUR:
C                           (( U CA )) (Z) = (Z)
C
C       VERSION SIMPLE PRECISION
C
C   PARAMETRES D'ENTREE:
C   -------------------
C   CA             : LA MATRICE DE CONDITIONNEMENT
C   MAC4,MAC7,MAC5 : LES POINTEURS ASSOCIES
C   R              : SECOND MEMBRE
C
C   PARAMETRE DE SORTIE:
C   -------------------
C   Z              : VECTEUR SOLUTION
C++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : P.JOLY  LABORATOIRE D'ANALYSE NUMERIQUE  PARIS 6
C++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION CA(*),Z(NTDL),R(NTDL)
      DIMENSION MAC4(*),MAC5(*),MAC7(NTDL)
      DOUBLE PRECISION S
C
C     LA DESCENTE  ( L CA )  (Z) = (R)
C     --------------------------------
C
      DO 1 I=1,NTDL
      S=R(I)
      DO 2 K=MAC4(I)+1,MAC7(I)
      J=MAC5(K)
      S=S-CA(K)*Z(J)
2     CONTINUE
      Z(I)=S
1     CONTINUE
C
C     LA REMONTEE   ( U CA )  (Z) = (Z)
C     ---------------------------------
C
      DO 3 I=NTDL,1,-1
      S=Z(I)
      DO 4 K=MAC7(I)+1,MAC4(I+1)-1
      J=MAC5(K)
      S=S-CA(K)*Z(J)
4     CONTINUE
      Z(I)=S*CA(MAC4(I+1))
3     CONTINUE
      RETURN
C
      END
