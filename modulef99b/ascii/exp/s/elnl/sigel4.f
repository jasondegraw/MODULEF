      SUBROUTINE SIGEL4(NDIM,NFAC,NTDL,NSOCO,VECN,PM,B,BEM)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : RECALCULER LE SECOND MEMBRE A CHAQUE ITERATION DANS
C ---    L'ALGORITHME DE BERMUDEZ-VIANO POUR LE PROBLEME
C       DE CONTACT UNILATERAL SANS FROTTEMENT EN ELASTICITE.
C       SOUS-PROGRAMME APPELLE PAR SIGELA.
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRE D'ENTRE:
C -----------------
C    NDIM :        DIMENSION D'ESPACE
C    NFAC :        NOBRE DE FACES (ARETES) DE LA SURFACE
C                  DE CONTACT.
C    NTDL :        NOMBRE DE DGREES DE LIBERTE
C    NSOCO:        TABLEAU NDIM*NFAC DES NUMEROS DES SOMMETS
C                  SUR LA SURFACE DE CONTACT.
C    VECN :        TABLEAU NDIM*NFAC DES VECTEURS NORMALES
C                  A LES FACES (ARETES) DE CONTACT.
C    PM   :        TABLEAU NDIM*NFAC DES MULTIPLICATEURS
C    B    :        SECOND MEMBRE FIXE
C PARAMETRE DE SORTIE:
C -------------------
C    BEM  :        SECOND MEMBRE APRES MODIFICATION
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : J.M. VIANO REY.SANTIAGO DE COMPOSTELA.1984
C ..........................................................
      DOUBLE PRECISION VECN,B,BEM,PM
      DIMENSION NSOCO(*),VECN(*),B(*),BEM(*),PM(*)
C
C
      DO 1 I = 1,NTDL
         BEM(I) = B(I)
    1 CONTINUE
C
      DO 4 I = 1,NFAC
        II = NDIM*(I-1)
        DO 3 J = 1,NDIM
           MIJ = NSOCO(II + J)
           NS  = II + J
           L   = NDIM*(MIJ - 1)
           DO 2 K = 1,NDIM
              BEM(L + K) = BEM(L + K) - VECN(II + K)*PM(NS)
    2      CONTINUE
    3   CONTINUE
    4 CONTINUE
      END
