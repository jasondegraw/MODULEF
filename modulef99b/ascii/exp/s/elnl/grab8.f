      SUBROUTINE GRAB8(X,Y,Z,PHI,DETC,POID,FGRAD)
C *******************************************************************
C S.P APPELLE PAR COTAE POUR L HEXAEDRE Q1
C -------------------------------------------------------------------
C
C    PARAMETRES ENTREE :
C    -----------------
C       X(8),Y(8),Z(8) : COORDONNEES DES SOMMETS
C    PARAMETRES DE SORTIE :
C    ---------------------
C       PHI            : GRADIENTS DES FONCTION DE BASE AU CENTRE
C       DETC           : VOLUME DE L ELEMENT
C       POID           : PRODUIT,AU POINTS D'INTEGRATION,DU POIDS PAR
C                        LA VALEUR DU DETERMINANT EN CE POINT
C       FGRAD          : FGRAD(L,J,K) GRADIENT DANS LA K-IEME DIRECTION
C                        AU L-IEME POINT DE GAUSS DE LA FONCTION DE
C                        BASE ASSOCIEE AU NOEUD J
C -------------------------------------------------------------------
      DOUBLE PRECISION ADET,DET,DETC,F11,F12,F13,F21,F22,F23,F31,F32,
     +                 F33,G11,G12,G13,G21,G22,G23,G31,G32,G33,XI,YI,ZI
     +                ,POID,FGRAD,PHI
     +                ,AI11,AI12,AI13,AI14,AI15,AI16,AI17,AI18,
     +                 AI21,AI22,AI23,AI24,AI25,AI26,AI27,AI28,AI31,
     +                 AI32,AI33,AI34,AI35,AI36,AI37,AI38,CAL,CAL1,
     +                 CF11,CF11Y,CF11YZ,CF11Z,CF12,CF12Z,CF13,CF21,
     +                 CF21Y,CF21YZ,CF21Z,CF22,CF22Z,CF23,CF31,CF31Y,
     +                 CF31YZ,CF31Z,CF32,CF32Z,CF33,XAL,XG,XXG,
     +                 YG,YYG,ZG,ZZG,X21,X21P,Y21,Y21P,Z21,Z21P,
     +                 X43,X43P,Y43,Y43P,Z43,Z43P,X65,X65P,Y65,Y65P,
     +                 Z65,Z65P,X87,X87P,Y87,Y87P,Z87,Z87P
      DIMENSION IEPS(3,8),X(*),Y(*),Z(*),PHI(8,3),
     +          POID(8),FGRAD(8,8,3)
      DATA IEPS/3*-1,1,2*-1,2*1,2*-1,1,-1,2*-1,2*1,-1,1,3*1,-1,2*1/
C     ---------------------------------------------
C     COMPUTATION OF THE GRAD OG BASIS FONCTIONS AT
C     THE CENTER OF EACH ELEMENT
C     ---------------------------------------------
      F11 = 0.
      F12 = 0.
      F13 = 0.
      F21 = 0.
      F22 = 0.
      F23 = 0.
      F31 = 0.
      F32 = 0.
      F33 = 0.
      DO 21 I = 1,8
            IX = IEPS(1,I)
            IY = IEPS(2,I)
            IZ = IEPS(3,I)
            XI = X(I)
            YI = Y(I)
            ZI = Z(I)
            F11 = F11+.125*XI*IX
            F12 = F12+.125*XI*IY
            F13 = F13+.125*XI*IZ
            F21 = F21+.125*YI*IX
            F22 = F22+.125*YI*IY
            F23 = F23+.125*YI*IZ
            F31 = F31+.125*ZI*IX
            F32 = F32+.125*IY*ZI
            F33 = F33+.125*ZI*IZ
   21 CONTINUE
      DET = F11*(F22*F33-F23*F32)-F12*(F21*F33-F31*F23)
     +      +F13*(F21*F32-F31*F22)
      ADET = 1./DET
      DETC = DET*8
      G11  =  ADET*(F22*F33-F23*F32)
      G21  = -ADET*(F21*F33-F31*F23)
      G31  =  ADET*(F21*F32-F31*F22)
      G12  = -ADET*(F12*F33-F32*F13)
      G22  =  ADET*(F11*F33-F13*F31)
      G32  = -ADET*(F11*F32-F12*F31)
      G13  =  ADET*(F12*F23-F22*F13)
      G23  = -ADET*(F11*F23-F21*F13)
      G33  =  ADET*(F11*F22-F12*F21)
C
      DO 22 I = 1,8
         IX = IEPS(1,I)
         IY = IEPS(2,I)
         IZ = IEPS(3,I)
         PHI(I,1) = .125*(IX*G11+IY*G21+IZ*G31)
         PHI(I,2) = .125*(IX*G12+IY*G22+IZ*G32)
         PHI(I,3) = .125*(IX*G13+IY*G23+IZ*G33)
   22 CONTINUE
      CAL = 1.
      XAL = .5773502691
      X21  = X(2) - X(1)
      X21P = X(2) + X(1)
      Y21  = Y(2) - Y(1)
      Y21P = Y(2) + Y(1)
      Z21  = Z(2) - Z(1)
      Z21P = Z(2) + Z(1)
C
      X43  = X(4) - X(3)
      X43P = X(4) + X(3)
      Y43  = Y(4) - Y(3)
      Y43P = Y(4) + Y(3)
      Z43  = Z(4) - Z(3)
      Z43P = Z(4) + Z(3)
C
      X65  = X(6) - X(5)
      X65P = X(6) + X(5)
      Y65  = Y(6) - Y(5)
      Y65P = Y(6) + Y(5)
      Z65  = Z(6) - Z(5)
      Z65P = Z(6) + Z(5)
C
      X87  = X(8) - X(7)
      X87P = X(8) + X(7)
      Y87  = Y(8) - Y(7)
      Y87P = Y(8) + Y(7)
      Z87  = Z(8) - Z(7)
      Z87P = Z(8) + Z(7)
C
C
      CF11  = .125*(X21-X43+X65-X87)
      CF21  = .125*(Y21-Y43+Y65-Y87)
      CF31  = .125*(Z21-Z43+Z65-Z87)
      CF12  = .125*(-X21P+X43P-X65P+X87P)
      CF22  = .125*(-Y21P+Y43P-Y65P+Y87P)
      CF32  = .125*(-Z21P+Z43P-Z65P+Z87P)
      CF13  = .125*(-X21P-X43P+X65P+X87P)
      CF23  = .125*(-Y21P-Y43P+Y65P+Y87P)
      CF33  = .125*(-Z21P-Z43P+Z65P+Z87P)
      CF11Y = .125*(-X21-X43-X65-X87)
      CF21Y = .125*(-Y21-Y43-Y65-Y87)
      CF31Y = .125*(-Z21-Z43-Z65-Z87)
      CF11Z = .125*(-X21+X43+X65-X87)
      CF21Z = .125*(-Y21+Y43+Y65-Y87)
      CF31Z = .125*(-Z21+Z43+Z65-Z87)
      CF12Z = .125*(X21P-X43P-X65P+X87P)
      CF22Z = .125*(Y21P-Y43P-Y65P+Y87P)
      CF32Z = .125*(Z21P-Z43P-Z65P+Z87P)
      CF11YZ = -.125*(-X21-X43+X65+X87)
      CF21YZ = -.125*(-Y21-Y43+Y65+Y87)
      CF31YZ = -.125*(-Z21-Z43+Z65+Z87)
      DO 1 IAL = 1,8
           XG = XAL*IEPS(1,IAL)
           YG = XAL*IEPS(2,IAL)
           ZG = XAL*IEPS(3,IAL)
C
C          COMPUTATION OF F AND G AT THE GAUSS POINT IAL
C          ---------------------------------------------
           F11 = CF11+CF11Y*YG+CF11Z*ZG+CF11YZ*YG*ZG
           F21 = CF21+CF21Y*YG+CF21Z*ZG+CF21YZ*YG*ZG
           F31 = CF31+CF31Y*YG+CF31Z*ZG+CF31YZ*YG*ZG
           F12 = CF12+CF11Y*XG+CF12Z*ZG+CF11YZ*XG*ZG
           F22 = CF22+CF21Y*XG+CF22Z*ZG+CF21YZ*XG*ZG
           F32 = CF32+CF31Y*XG+CF32Z*ZG+CF31YZ*XG*ZG
           F13 = CF13+CF11Z*XG+CF12Z*YG+CF11YZ*XG*YG
           F23 = CF23+CF21Z*XG+CF22Z*YG+CF21YZ*XG*YG
           F33 = CF33+CF31Z*XG+CF32Z*YG+CF31YZ*XG*YG
           DET = F11*(F22*F33-F23*F32)-F12*(F21*F33-F31*F23)
     +           +F13*(F21*F32-F31*F22)
           ADET = 1./DET
           G11 =  ADET*(F22*F33-F23*F32)
           G21 = -ADET*(F21*F33-F31*F23)
           G31 =  ADET*(F21*F32-F31*F22)
           G12 = -ADET*(F12*F33-F32*F13)
           G22 =  ADET*(F11*F33-F13*F31)
           G32 = -ADET*(F11*F32-F12*F31)
           G13 =  ADET*(F12*F23-F22*F13)
           G23 = -ADET*(F11*F23-F21*F13)
           G33 =  ADET*(F11*F22-F12*F21)
C
C           COMPUTATION OF FGRAD
C           ------------------------
           XXG = 1.-XG
           YYG = 1.-YG
           ZZG = 1.-ZG
           FGRAD(IAL,1,1) = .125*(-G11*YYG*ZZG-G21*XXG*ZZG-G31*XXG*YYG)
           FGRAD(IAL,1,2) = .125*(-G12*YYG*ZZG-G22*XXG*ZZG-G32*XXG*YYG)
           FGRAD(IAL,1,3) = .125*(-G13*YYG*ZZG-G23*XXG*ZZG-G33*XXG*YYG)
           XXG  = 1.+XG
           FGRAD(IAL,2,1) = .125*(G11*YYG*ZZG-G21*XXG*ZZG-G31*XXG*YYG)
           FGRAD(IAL,2,2) = .125*(G12*YYG*ZZG-G22*XXG*ZZG-G32*XXG*YYG)
           FGRAD(IAL,2,3) = .125*(G13*YYG*ZZG-G23*XXG*ZZG-G33*XXG*YYG)
           YYG  = 1.+YG
           FGRAD(IAL,3,1) = .125*(G11*YYG*ZZG+G21*XXG*ZZG-G31*XXG*YYG)
           FGRAD(IAL,3,2) = .125*(G12*YYG*ZZG+G22*XXG*ZZG-G32*XXG*YYG)
           FGRAD(IAL,3,3) = .125*(G13*YYG*ZZG+G23*XXG*ZZG-G33*XXG*YYG)
           XXG  = 1.-XG
           FGRAD(IAL,4,1) = -.125*(G11*YYG*ZZG-G21*XXG*ZZG+G31*XXG*YYG)
           FGRAD(IAL,4,2) = -.125*(G12*YYG*ZZG-G22*XXG*ZZG+G32*XXG*YYG)
           FGRAD(IAL,4,3) = -.125*(G13*YYG*ZZG-G23*XXG*ZZG+G33*XXG*YYG)
           YYG  = 1.-YG
           ZZG  = 1.+ZG
           FGRAD(IAL,5,1) = .125*(-G11*YYG*ZZG-G21*XXG*ZZG+G31*XXG*YYG)
           FGRAD(IAL,5,2) = .125*(-G12*YYG*ZZG-G22*XXG*ZZG+G32*XXG*YYG)
           FGRAD(IAL,5,3) = .125*(-G13*YYG*ZZG-G23*XXG*ZZG+G33*XXG*YYG)
           XXG  = 1.+XG
           FGRAD(IAL,6,1) = -.125*(-G11*YYG*ZZG+G21*XXG*ZZG-G31*XXG*YYG)
           FGRAD(IAL,6,2) = -.125*(-G12*YYG*ZZG+G22*XXG*ZZG-G32*XXG*YYG)
           FGRAD(IAL,6,3) = -.125*(-G13*YYG*ZZG+G23*XXG*ZZG-G33*XXG*YYG)
           YYG  = 1.+YG
           FGRAD(IAL,7,1) = .125*(G11*YYG*ZZG+G21*XXG*ZZG+G31*XXG*YYG)
           FGRAD(IAL,7,2) = .125*(G12*YYG*ZZG+G22*XXG*ZZG+G32*XXG*YYG)
           FGRAD(IAL,7,3) = .125*(G13*YYG*ZZG+G23*XXG*ZZG+G33*XXG*YYG)
           XXG  = 1.-XG
           FGRAD(IAL,8,1) = .125*(-G11*YYG*ZZG+G21*XXG*ZZG+G31*XXG*YYG)
           FGRAD(IAL,8,2) = .125*(-G12*YYG*ZZG+G22*XXG*ZZG+G32*XXG*YYG)
           FGRAD(IAL,8,3) = .125*(-G13*YYG*ZZG+G23*XXG*ZZG+G33*XXG*YYG)
           POID(IAL)      = CAL * DET
    1 CONTINUE
      END
