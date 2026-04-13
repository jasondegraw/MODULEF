        SUBROUTINE DOGDNP(E1COR,DLAM,F,AN,DX,D2X,INCOMP,MODE)
C ******************************************************************
C          SUBROUTINE DOGDNP (CAS NDIM = 2)
C ******************************************************************
C  CETTE SUBROUTINE EST UTILISEE DANS DIRICA
C  POUR LA RESOLUTION D UN PROBLEME D ELASTICITE NON LINEAIRE
C EN CONTRAINTES PLANES.L'ENERGIE EST DE TYPE OGDEN
C    W=E1*.5*(F(1)**2+F(2)**2+F(3)**2-3.)
C     +E2*.5*((F(1)*F(2))**2+(F(2)*F(3))**2+(F(3)*F(1))**2-3.)
C     +A*((F(1)*F(2)*F(3))**2-1.)-B*LOG(F(1)*F(2)*F(3))
C     +(E1COR-E1)*(F(1)**2+F(2)**2)-DLAM(1)*F(1)-DLAM(2)*F(2)
C                   OU
C     B=E1+2*(E2+A)
C
C ...................................................................
C     PARAMETRES :
C     ----------
C       ENTREES: F(3) POINT OU LA FONCTION EST CALCULEE
C                DLAM(3) TERMES DU PREMIER ORDRE
C                E1COR  =  1ER COEFF DE L'ENERGIE
C                MODE  =  -1 SI CALCUL DE W ET INITIALISATION DES
C                          CONSTANTES
C                      =  0 SI CALCUL DE W
C                      =  1 SI CALCUL DE SES DERIVEES
C       SORTIES: DX(3)  =  GRADIENT DE L'ENERGIE
C               D2X(3,3) = HESSIEN DE L'ENERGIE
C               AN = VALEUR DIAGONALE MINIMALE POUR RENDRE
C                  LE HESSIEN DEFINI  POSITIF (MODE = 1)
C                  = VALEUR DE W (MODE = 0)
C               INCOMP = 0
C -----------------------------------------------------------------
      COMMON/COMPOR/LOI,NBRCT,NDSD,NDSDE,CTES(100)
       COMMON/STOK/E2,E1,A,B,AA,E15,E25
       DIMENSION F(3),DX(3),D2X(3,3),DLAM(3)
        DOUBLE PRECISION F,DX,D2X,CTES,E2,E1,A,B,AA,BB,E1COR,
     +    F11,F22,F33,F21,F32,F13,AI3,AI3B,AN,F123,DLAM,DELT,E15,E25
C
C                     INITIALISATION
       IF(MODE.EQ.-1) THEN
            E2   =  CTES(NDSDE)
            A    =  CTES(NDSD+NDSDE)
            E1   =  CTES(NBRCT+NDSDE)
            E15 = E1COR*.5
            E25 =  E2*.5
            INCOMP = 0
            B=E1+2*(A+E2)
            AA=1./B
        END IF
       F11=F(1)**2
       F22=F(2)**2
       F33=B/(E1+E2*(F11+F22)+A*2*F11*F22)
C
C        CALCUL DE AN = W
C        ================
       IF(MODE.NE.1)THEN
C
            F123=F11*F22*F33
            AI3B=0.
            IF(A.LT.E1*1.E6)AI3B=A*(F123-1.)-B*.5*LOG(F123)
            AN = ((E15+E25*(F22+F33))*F(1)-DLAM(1))*F(1)
     +           +((E25*F33+E15)*F(2)-DLAM(2))*F(2)
     +           +E1*.5*F33+AI3B-1.5*(E1+E2)
C
C               CALCUL DES DERIVEES
       ELSE
            F13=F33*(E1+E2*F11)
            F32=F33*(E1+E2*F22)
            DX(1)=(E1COR+E2*F22)*F(1)-DLAM(1)-F32/F(1)
            DX(2)=(E1COR+E2*F11)*F(2)-DLAM(2)-F13/F(2)
            D2X(1,1)=E1COR+E2*F22+F32*(1./F11
     +               +2*F33*(E2+2*A*F22)*AA)
            D2X(2,2)=E1COR+E2*F11+F13*(1./F22
     +               +2*F33*(E2+2*A*F11)*AA)
            D2X(2,1)=2*F(2)*F(1)*(E2+AA*F33**2*(2*A*E1-E2**2))
            DELT=SQRT(4*D2X(2,1)**2+(D2X(1,1)-D2X(2,2))**2)
            AN=MAX(0.D0,(DELT-D2X(1,1)-D2X(2,2))*.5+E1COR)
       END IF
       END
