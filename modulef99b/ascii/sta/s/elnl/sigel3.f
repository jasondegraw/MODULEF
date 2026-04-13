      SUBROUTINE SIGEL3(NDIM,NFAC,NSOCO,VECN,OMEGA,MUDL,A)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT:  MODIFIER LA MATRICE DE RAIDEUR DANS L'ALGORIHME
C ---   DE BERMUDEZ-VIANO POUR LE PROBLEME DE CONTACT
C       UNILATERAL SANS FROTTEMENT EN ELASTICITE.
C       SOUS-PROGRAMME APPELE PAR SIGELA.
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES D'ENTREE:
C -------------------
C       NDIM         : DIMENSION D'ESPACE
C       NFAC         : NOMBRE DE FACES (ARETES) SUR L'OBSTACLE
C       NSOCO        : TABLEAU LE LONGEUR NDIM*NFAC DES NUMERO
C                      DES SOMMETS SUR LA SURFACE DE CONTACT
C       VECN         : TABLEAU DE LONGEUR NDIM*NFAC DES VECTEURS
C                      NORMALES A LES FACES (ARETES)DE CONTACT
C       OMEGA        : PARAMETRE POUR L'ALGORITHME
C       MUDL         : POINTEUR SUR LES COEFFICIENTS DIAGONAUX
C       A            : EN ENTREE MATRICE DE RAIDEUR
C                      EN SORTIE MATRICE MODIFIEE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR: J.M. VIANO REY.SANTIAGO DE COMPOSTELA.1984
C .........................................................
      DOUBLE PRECISION VECN,OMEGA,A
      DIMENSION NSOCO(*),VECN(*),MUDL(*),A(*)
C
C
      DO 4 NC = 1,NFAC
         II = NDIM*(NC-1)
         DO 3 ND = 1,NDIM
            NS = NSOCO(II+ND)
            NL = NDIM*(NS-1)
            DO 2 K = 1,NDIM
               I = NL + K
               DO 1 L = 1,K
                  J = NL + L
                  KK= MUDL(I+1)-I+J
                  A(KK) = A(KK) + OMEGA*VECN(II+K)*VECN(II+L)
    1          CONTINUE
    2       CONTINUE
    3    CONTINUE
    4 CONTINUE
      END
