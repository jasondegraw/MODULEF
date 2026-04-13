      SUBROUTINE COFBI(COEF,RR,E1,PHI,DETC,POID,FGRAD,NNOD,NDIM,
     +                NGAUSS,NPOIN)
C *******************************************************************
C
C            SOUS-PROGRAMME COFBI
C
C *******************************************************************
C
C BUT : CREATION DES MATRICES ELEMENTAIRES
C ---
C
C ......................................................................
C     PROGRAMMEUR : PATRICK LE TALLEC  MARINA VIDRASCU
C --------------------------------------------------------------------
C
C    PARAMETRES ENTREE :
C    -----------------
C       RR             : COEFFICIENT DE REGULARISATION
C       E1             : COEFFICIENT DU LAPLACIEN
C       PHI            : TAB (NNOD,NDIM) GRADIENTS DES FONCTION DE BASE
C       DETC           : VOLUME DES SOUS-ELEMENTS
C       POID           : PRODUIT,AU POINTS D'INTEGRATION,DU POIDS PAR
C                        LA VALEUR DU DETERMINANT EN CE POINT
C       FGRAD          : FGRAD(L,J,K) GRADIENT DANS LA K-IEME DIRECTION
C                        AU L-IEME POINT DE GAUSS DE LA FONCTION DE
C                        BASE ASSOCIEE AU NOEUD J
C       NNOD           : NOMBRE DE NOEUDS DE L'ELEMENT
C       NDIM           : DIMENSION DE L'ESPACE
C       NGAUSS         : NOMBRE DE POINTTS D'INTEGRATIONS (EN VITESSE)
C       NPOIN          : NOMBRE DE POINTTS D'INTEGRATIONS (EN PRESSION)
C    PARAMETRES DE SORTIE :
C    ---------------------
C       COEF           : DEMIE-MATRICE SUPERIEURE
C -------------------------------------------------------------------
C     COMPUTE GENERAL ELEMENTARY STIFFNESS MATRIX
      DOUBLE PRECISION PHI,PHII,RR,COEF,POID,FGRAD,DETC,
     +                 E1,SO1,SO2
      DIMENSION PHI(NPOIN,NNOD,NDIM),COEF(*),
     +          POID(NGAUSS),FGRAD(NGAUSS,NNOD,NDIM),DETC(NPOIN)
C     INITIALISATION OF COEF
C     ----------------------
      LCOEF = NNOD*(NNOD+1)/2
      CALL AZEROD(LCOEF,1,1,COEF)
      IA     = 1
      DO 1 J = 1,NNOD
      DO 1 I = 1,J
C          ------- CALCUL DE COEF(I,J) ------
           SO1 = 0.D0
           DO 2 L = 1,NGAUSS
                SO2 = 0.
                DO 3 K = 1,NDIM
                     SO2 = SO2 + FGRAD(L,I,K)*FGRAD(L,J,K)
    3           CONTINUE
                SO1 = SO1 + SO2*POID(L)
    2      CONTINUE
           PHII = 0.
           DO 4 M = 1,NPOIN
           DO 4 K = 1,NDIM
                PHII = PHII + DETC(M) * PHI(M,I,K) * PHI(M,J,K)
    4      CONTINUE
                COEF(IA) = E1 * SO1 + RR * PHII
           IA       = IA + 1
    1  CONTINUE
      END
