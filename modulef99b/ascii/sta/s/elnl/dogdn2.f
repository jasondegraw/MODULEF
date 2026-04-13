        SUBROUTINE DOGDN2(E1COR,DLAM,F,AN,DX,D2X,INCOMP,MODE)
C ******************************************************************
C          SUBROUTINE DOGDN2 (CAS NDIM = 2)
C ******************************************************************
C  CETTE SUBROUTINE EST UTILISEE DANS DIRICA
C  POUR LA RESOLUTION D UN PROBLEME D ELASTICITE NON LINEAIRE
C  COMPRESSIBLE OU INCOMPRESSIBLE . L ENERGIE EST DE TYPE OGDEN
C  W(I1,I2,I3) = 0.5*E1COR(I1-3)+0.5*E2*(I2-3)+A*((I3)**2-1)-
C              (E1+2*E2+2*A)*LN(I3)-DLAM(I)*F(I)
C
C      PAR AILLEURS,SI A PLUS GRAND QUE E1*1.D6,ON CONSIDERE
C      QUE LE MATERIAU EST INCOMPRESSIBLE,ON POSE INCOMP = 1,
C      I2 = 1,ET ON ELIMINE F(2) PAR F(2) = 1./F(1).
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
C               INCOMP  =  1 SI ON ELIMINE F(2) (VOIR BUT)
C -----------------------------------------------------------------
      COMMON/COMPOR/LOI,NBRCT,NDSD,NDSDE,CTES(100)
       COMMON/STOK/E2,E1,A,B,AA,E15,E25
       DIMENSION F(3),DX(3),D2X(3,3),DLAM(3)
        DOUBLE PRECISION F,DX,D2X,CTES,E2,E1,A,B,AA,BB,E1COR,
     +    F11,F22,F33,F21,F32,F13,AI3,AI3B,AN,F123,DLAM,DET,E15,E25
C
C                     INITIALISATION
       IF(MODE.EQ.-1) THEN
            E2   =  CTES(NDSDE)
            A    =  CTES(NDSD+NDSDE) + E2*.5D0
            E1   =  CTES(NBRCT+NDSDE) + E2
            B    =  E1+2*A
            AA = 2.D0*A
            E25 = E1COR+E2
            E15 = E25*.5D0
            INCOMP = 0
            IF(A.GT.E1*1.D6)INCOMP = 1
        END IF
C
C        CALCUL DE AN = W
       IF(MODE.NE.1)THEN
C
C                         1) CAS COMPRESSIBLE
            IF(INCOMP.NE.1) THEN
                 F123 = F(1)*F(2)
                 DET = +1.E30
                 IF(F123.GT.0.) DET = A*(F123**2-1.D0)-B*LOG(F123)
                 AN = (E15*F(1)-DLAM(1))*F(1)+(E15*F(2)-DLAM(2))*F(2)
     +              +DET-E25
C
C                        2) CAS INCOMPRESSIBLE
            ELSE
                 F(2) = 1.D0/F(1)
                 AN = (E15*F(1)-DLAM(1))*F(1)+(E15*F(2)-DLAM(2))*F(2)
     +              -E25
            END IF
C
C               CALCUL DES DERIVEES
       ELSE
C              1)CAS COMPRESSIBLE
            IF(INCOMP.NE.1) THEN
                 F11 = F(1)**2
                 F22 = F(2)**2
                 F123 = F(1)*F(2)
                 AI3B = AA*F123-B/F123
                 DX(1) = E25*F(1)-DLAM(1)+AI3B*F(2)
                 DX(2) = E25*F(2)-DLAM(2)+AI3B*F(1)
                 D2X(1,1) = E25+B/F11+AA*F22
                 D2X(2,2) = E25+B/F22+AA*F11
                 D2X(2,1) = 2.D0*AA*F123
                 AN =  ABS(AI3B)*(1.D0+ABS(F(1))+ABS(F(2)))
        ELSE
C
C                              2) CAS INCOMPRESSIBLE
                     F(2) = 1.D0/F(1)
                     F22 = F(2)**2
                     DX(1) = E25*F(1)*(1.D0-F22**2)-DLAM(1)+DLAM(2)*F22
                     AN = F22*(2.D0*DLAM(2)*F(2)-3.D0*E25*F22)
                     D2X(1,1) = E25-AN
            END IF
       END IF
       END
