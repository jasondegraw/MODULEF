        SUBROUTINE DOGDN3(E1COR,DLAM,F,AN,DX,D2X,INCOMP,MODE)
C ******************************************************************
C          SUBROUTINE DOGDN3 (CAS NDIM = 3)
C ******************************************************************
C  CETTE SUBROUTINE EST UTILISEE DANS DIRICA
C  POUR LA RESOLUTION D UN PROBLEME D ELASTICITE NON LINEAIRE
C  COMPRESSIBLE OU INCOMPRESSIBLE . L ENERGIE EST DE TYPE OGDEN
C  W(I1,I2,I3) = 0.5*E1COR(I1-3)+0.5*E2*(I2-3)+A*((I3)**2-1)-
C              (E1+2*E2+2*A)*LN(I3)-DLAM(I)*F(I)
C
C      PAR AILLEURS,SI A PLUS GRAND QUE E1*1.D6,ON CONSIDERE
C      QUE LE MATERIAU EST INCOMPRESSIBLE,ON POSE INCOMP = 1,
C      I3 = 1,ET ON ELIMINE F(3) PAR F(3) = 1./(F(2)*F(1)).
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
C               INCOMP  =  1 SI ON ELIMINE F(3) (VOIR BUT)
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
            A    =  CTES(NDSD+NDSDE)
            E1   =  CTES(NBRCT+NDSDE)
            B    =  E1+2*E2+2*A
            AA = 2.D0*A
            E15 = E1COR*.5D0
            E25 =  E2*.5D0
            INCOMP = 0
            IF(A.GT.E1*1.D6)INCOMP = 1
        END IF
C
C        CALCUL DE AN = W
       IF(MODE.NE.1)THEN
C
C                         1) CAS COMPRESSIBLE
            IF(INCOMP.NE.1) THEN
                 F123 = F(1)*F(2)*F(3)
                 DET = +1.E30
                 IF(F123.GT.0.) DET = A*(F123**2-1.D0)-B*LOG(F123)
                 AN = ((E25*F(2)**2+E15)*F(1)-DLAM(1))*F(1)
     +             +((E25*F(3)**2+E15)*F(2)-DLAM(2))*F(2)
     +             +((E25*F(1)**2+E15)*F(3)-DLAM(3))*F(3)
     +             +DET-1.5D0*(E2+E1COR)
C
C                        2) CAS INCOMPRESSIBLE
            ELSE
                 F(3) = 1.D0/(F(2)*F(1))
                 AN = ((E25*F(2)**2+E15)*F(1)-DLAM(1))*F(1)
     +             +((E25*F(3)**2+E15)*F(2)-DLAM(2))*F(2)
     +             +((E25*F(1)**2+E15)*F(3)-DLAM(3))*F(3)
     +             -1.5D0*(E2+E1COR)
            END IF
C
C               CALCUL DES DERIVEES
       ELSE
C              1)CAS COMPRESSIBLE
            IF(INCOMP.NE.1) THEN
                 F11 = F(1)**2
                 F22 = F(2)**2
                 F33 = F(3)**2
                 F21 = F(2)*F(1)
                 F32 = F(3)*F(2)
                 F13 = F(1)*F(3)
                 F123 = F(1)*F32
                 AI3B = AA*F123-B/F123
                 DX(1) = E1COR+E2*(F22+F33)
                 DX(2) = E1COR+E2*(F33+F11)
                 DX(3) = E1COR+E2*(F11+F22)
                 D2X(1,1) = DX(1)+B/F11+AA*F22*F33
                 D2X(2,2) = DX(2)+B/F22+AA*F33*F11
                 D2X(3,3) = DX(3)+B/F33+AA*F11*F22
                 D2X(2,1) = 2.D0*(E2*F21+AA*F(3)*F123)
                 D2X(3,2) = 2.D0*(E2*F32+AA*F(1)*F123)
                 D2X(3,1) = 2.D0*(E2*F13+AA*F(2)*F123)
                 DX(1) = DX(1)*F(1)-DLAM(1)+AI3B*F32
                 DX(2) = DX(2)*F(2)-DLAM(2)+AI3B*F13
                 DX(3) = DX(3)*F(3)-DLAM(3)+AI3B*F21
                 AN = 2.D0*E2*(ABS(F21)+ABS(F32)+ABS(F13))
     +              +ABS(AI3B)*(ABS(F(1))+ABS(F(2))+ABS(F(3)))
            ELSE
C
C                              2) CAS INCOMPRESSIBLE
                  F21 = F(1)*F(2)
                  F(3) = 1.D0/F21
                  F13 = F(1)*F(3)
                  F32 = F(2)*F(3)
                  F11 = F32**2
                  F22 = F13**2
                  AI3B = (E1COR*F(3)-DLAM(3))*F(3)-E2*F21**2
                  DX(1) = E1COR*F(1)-DLAM(1)-(E2*F11+AI3B)*F32
                  DX(2) = E1COR*F(2)-DLAM(2)-(E2*F22+AI3B)*F13
                  D2X(2,1) = (2.D0*E1COR*F(3)-DLAM(3))*F(3)**2
     +                    +2.D0*E2*F21
                  D2X(1,1) = E1COR+(3.D0*E2*F11+D2X(2,1)*F21+AI3B)*F11
                  D2X(2,2) = E1COR+(3.D0*E2*F22+D2X(2,1)*F21+AI3B)*F22
                  AN = 2.D0*E2*(ABS(F21)+ABS(F32)+ABS(F13))+ABS(AI3B)
     +              *(ABS(F(1))+ABS(F(2))+ABS(F(3)))
            END IF
       END IF
       END
