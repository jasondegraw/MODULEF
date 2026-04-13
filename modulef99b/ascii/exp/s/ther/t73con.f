      SUBROUTINE T73CON(VOL,NOTEL,COND)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT  :  CET UTILITAIRE CALCULE EN THERMIQUE TRIDIM :
C   ---                    COND LA MATRICE DE CONDUCTIVITE
C   PARAMETRES D ENTREE :
C   -------------------
C   NOTEL    : CODE D ISOTROPIE (<0 ANISOTROPE) (>0 ISOTROPE)
C   VOL      : TABLEAU DES DONNEES PHYSIQUES VOLUMIQUES
C
C   PARAMETRE DE SORTIE :
C   -------------------
C   COND     : LE RESULTAT
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR  : PL GEORGE  INRIA JANVIER 1983
C  ..................................................................
      DIMENSION VOL(*),NOTEL(*),COND(3,*)
C
      CALL AZEROR(1,1,9,COND)
      IF ( NOTEL(1) ) 3,3,1
C
C     CAS ISOTROPE
C
    1 CONTINUE
      DO 2 I=1,3
         COND(I,I)=VOL(1)
    2 CONTINUE
      RETURN
C
C     SI ANISOTROPE VOL EST DEJA LA MATRICE DES COEFFICIENTS
C     DE CONDUCTIVITE , IL SUFFIT DE REALISER LA SYMETRIE
C
    3 CONTINUE
      L = 0
      DO 5 J=1,3
         DO 4 I=1,J
             L = L + 1
             COND(I,J) = VOL(L)
             COND(J,I) = VOL(L)
    4    CONTINUE
    5 CONTINUE
      END
