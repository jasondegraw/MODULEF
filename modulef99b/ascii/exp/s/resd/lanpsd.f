      SUBROUTINE LANPSD(M,HOUS,S,Y,X0,X1,V,U,W,YY,ALFA,BETA,EIGV,
     +                  VP,NTDL,NITER,IAGEN,IAADR,IANFRO,IAFRON,
     +                  IACOEF,ICMUA,ICAMAT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : ALGORITHME DE LANCZOS APPLIQUE A UN OPERATEUR DE DECOMPOSITION
C  ---   DE DOMAINE VERSION DOUBLE PRECISION
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C M       : SUPER TABLEAU DE TRAVAIL
C HOUS    : TABLEAU CONTENANT LES COMPOSANTES NON NECESSAIREMENT NULLES
C         : SERVANT AU CALCUL DES MATRICES ELEMENTAIRES DE HOUSEHOLDER
C Y,X0,X1,V,U,W : TABLEAUX DE TRAVAIL(DIM NTDL,SAUF W: 2*NTDL)
C ALFA    : TABLEAU CONTENANT EN SORTIE LA DIAGONALE DE LA MATRICE
C         : L-1*B*L-T TRIDIAGONALISEE
C BETA    :                             LA SOUS-DIAGONALE
C EIGV,VP : LES VALEURS PROPRES CALCULEES
C NITER   : NBRE D ITERATIONS A EFFECTUER OU ORDRE DE LA MATRICE
C           TRIDIAGONALE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : FREDERIC D HENNEZEL INRIA 1991
C  ...................................................................
      INTEGER P,P1,PNK1
      DOUBLE PRECISION Z,Z1,Y1,Y0
      DOUBLE PRECISION HOUS(*),S(NITER,*),Y(*),X0(*),X1(*),V(*),
     +          U(*),ALFA(*),BETA(*),EIGV(*),W(*),VP(NTDL,*),YY(NTDL,*)
      DIMENSION ICMUA(*),ICAMAT(*)
      DIMENSION M(*)
    6 FORMAT(' %% ERREUR LANCZR : MASSE NON INVERSIBLE'/)               #F
 9999 FORMAT(' VALEURS PROPRES :'/1X,17('-')/4(I6,' : ',G12.4))         #F
  957 FORMAT(' ** WARNING LANCZR :',I6,' D.L. BLOQUES ',                #F
     +'RETROUVES AU LIEU DE',I6/'    ATTENTION AUX VALEURS PROPRES',    #F
     +      ' PROCHES DE ',G15.6)                                       #F
C   6 FORMAT(' %% ERROR LANCZR : MASS MATRIX NON INVERTIBLE'/)          #GB
C9999 FORMAT(' EIGENVALUES :'/1X,17('-')/4(I6,' : ',G12.4))             #GB
C 957 FORMAT(' ** WARNING LANCZR :',I6,' BLOCKED D.O.F. ',              #GB
C    +'FOUND INSTEEAD OF',I6/'   ATTENTION TO EIGENVALUES ',            #GB
C    +      ' CLOSE TO ',G15.6)                                         #GB
C                                           
      IMPRIM= IINFO('I')
C INITIALISATION DE Y1 POUR QUE LA PREMIERE AFFECTATION Y0=Y1
C AIT TOUJOURS UN SENS (COMPILATION SUR DN10000)
      Y1 = 0.
C
C     INITIALISATION DES SEUILS ET DES VECTEURS AUXILIAIRES
C     -----------------------------------------------------
C      EPS    = 1.0E-04     OPTIM
C      NENTRE = 1           OPTIM
      BETA(1)= 0
      Y(1)   = 1.
      X1(1)  = 0.
      DO 1 I=2,NTDL
         Y(I) = 0.
         X1(I) = 0.
    1 CONTINUE
C
C     LES ITERATIONS SUR LA TRIDIAGONALISATION DE LA MATRICE
C     ------------------------------------------------------
      DO 2 K=1,NITER
         Z = 0.D0
         DO 3 J=1,NTDL
            X0(J) = X1(J)
            YY(J,K) = Y(J)
            X1(J) = Y(J)
            Z     = Z + Y(J) * Y(J)
    3    CONTINUE
         Y0 = Y1
         Y1 = Z
C
C INVERSION DE L OPERATEUR DE POINCARE STEKLOV PRECOND. NEUMANN
C
         CALL POINCD(M,M,Y,IAGEN,IAADR,IANFRO,IAFRON,IACOEF,
     +                ICMUA,ICAMAT,V)
C
C        CALCUL DE ALFA(K) ET BETA(K)
C        ----------------------------
C        CALCUL DE : Z = (X1,V)/Y1
         CALL COEFD(X1,V,Y1,Z,NTDL)
         ALFA(K) = Z
         DO 4 J=1,NTDL
            Y(J) = V(J) - Z * X1(J)
    4    CONTINUE
C
C        SI K=1 ON SAUTE LE CALCUL DE BETA
C
         IF ( K .EQ. 1 ) GO TO 18
         CALL COEFD(X0,V,Y0,Z,NTDL)
         BETA(K) = Z
C
C        SI K=NTDL ON NE CALCULE PAS Y
C
         IF ( K .EQ. NTDL ) GO TO 2
         DO 7 J=1,NTDL
            Y(J) = Y(J) - Z * X0(J)
    7    CONTINUE
C
C      NORMALISATION ET REORTHOGONALISATION DE Y PAR RAPPORT AUX
C      VECTEURS DEJA CALCULES
C      CALCUL DE ZK+1=PK-1*PK-2* ... *P1*YK+1
C
         DO 8 I=2,K
            Z = 0.D0
            P = ( 2 * NTDL * (I-1) + I * (3-I) ) / 2
C
C       P EST L INDICE DANS HOUS DE LA 1-ERE COMPOSANTE NON NULLE DU
C       IEME VECTEUR
C
            NIP = NTDL - I + P
            DO 9 J=P,NIP
C
C           NTDL-I+P EST L INDICE DE LA DERNIERE COMP DU I EME VECTEUR
C
               L = J - P + I
C              L VARIE DE I A NTDL
               Z = Z + HOUS(J) * Y(L)
    9       CONTINUE
            Z = Z / HOUS(I)
            DO 10 J=I,NTDL
               JJ = P + J - I
               Y(J) = Y(J) - Z * HOUS(JJ)
   10       CONTINUE
    8    CONTINUE
C
C     CALCUL DU K+1 IEME VECTEUR DE HOUSEHOLDER ET DE LA
C     CONSTANTE CORRESPONDANTE
C
   18    Z = 0.D0
         K1 = K + 1
         DO 11 I=K1,NTDL
            Z = Z + Y(I) * Y(I)
   11    CONTINUE
         P = ( 2 * ( K * NTDL + 1 ) - K * (K-1) ) / 2
         PNK1 = P + NTDL - K - 1
         IF ( Z .LE. 10D-16 ) GO TO 12
         Z1 = Y(K+1)
         Z  = DSIGN(DSQRT(Z),Z1)
C
C     P EST L INDICE DE LA PREMIERE COMPOSANTE NON NULLE
C     DU K+1 IEME VECTEUR
C
         HOUS(P)   = Y(K+1) + Z
         HOUS(K+1) = HOUS(P) * Z
         IF ( K .EQ. NTDL-1 ) GO TO 15
         P1 = P + 1
         DO 13 J=P1,PNK1
C
C           LE K+1 IEME VECTEUR A NTDL-K COMPOSANTES NON NULLES
C           LA DERNIERE COMPOSANTE DU K+1 IEME VECTEUR A POUR INDICE
C           P+NTDL-K-1
C
            L = J - P + K + 1
            HOUS(J) = Y(L)
   13    CONTINUE
         GO TO 15
C
C        SI NORME DE Z EST NULLE,LE K+1 IEME VECTEUR EST NUL ET
C        LA CONSTANTE CORRESPONDANTE VAUT 1
C
   12    HOUS(K+1) = 1
         DO 16 J=P,PNK1
            HOUS(J) = 0
   16    CONTINUE
   15    CONTINUE
C
C        CALCUL DE XK+1 QUI EST DANS Y
C        XK+1=P1*P2* ... *PK*PK+1*EK+1
C
         DO 17 J=1,NTDL
            Y(J) = 0
   17    CONTINUE
         Y(K+1) = 1
         K1 = K + 1
         DO 19 I=2,K1
            Z = 0.D0
            L = K + 3 - I
            P = ( 2 * NTDL * (L-1) + L * (3-L) ) / 2
C
C           P EST L INDICE DU PREMIER ELEMENT DU L IEME VECT DE HOUS
C           L VARIE DE K+1  A 2
C
            NLP = NTDL - L + P
            DO 20 J=P,NLP
               MM = J - P + L
               Z  = Z + HOUS(J) * Y(MM)
   20       CONTINUE
            Z = Z / HOUS(L)
            DO 21 J= L,NTDL
               JJ   = P + J - L
               Y(J) = Y(J) - Z * HOUS(JJ)
   21       CONTINUE
   19    CONTINUE
    2 CONTINUE
C
C     CALCUL DES VALEURS ET VECTEURS PROPRES SUR LA MATRICE TRIDIAGONALE
C     ------------------------------------------------------
      CALL EA08CD(ALFA,BETA,EIGV,S,NITER,NITER,X0)
C
C     INVERSION DES VALEURS PROPRES
C
      DO 28 I=1,NITER
         EIGV(I)=1./EIGV(I)
   28 CONTINUE
      DO 30 K = 1,NITER
         DO 31 I = 1,NTDL
            VP(I,K) = 0.
            DO 32 J = 1,NITER
               VP(I,K) = VP(I,K) + YY(I,J)*S(J,K)
   32       CONTINUE
   31    CONTINUE
   30 CONTINUE
C
C     CLASSEMENT DES VALEURS PROPRES DANS L ORDRE CROISSANT
C     ---------------------------------------------- ------
      CALL REORDD(EIGV,VP,NITER,NTDL,1,0.)
C
      WRITE (IMPRIM,9999) (I,EIGV(I),I=1,NITER)
C
      END
