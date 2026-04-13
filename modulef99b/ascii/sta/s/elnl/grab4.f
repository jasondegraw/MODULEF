      SUBROUTINE GRAB4(X,Y,Z,PHI,DETC,POID,FGRAD)
C ***************************************************
C *          UTILITAIRE GRAB4                       *
C *                                                 *
C *   CONSTRUIRE LES GRADIENTS DES FONCTIONS        *
C *   DE BASE DE L ELEMENT HEXAEDRIQUE              *
C *   POUR LES PROBLEMES AXISYMETRIQUES             *
C *                                                 *
C ***************************************************
C
C ....................................................................
C ...................................................................
C     APPELE PAR COTAE
C ********************************************************************
C
C    PARAMETRES D ENTREE :
C    -------------------
C           X(4),Y(4) : COORDONNEES DES SOMMETS
C
C    PARAMETRES DE SORTIE :
C    --------------------
C           DETC      : VOLUME DE L  ELEMENT
C            PHI      : GRADIENT MOYEN DES FONCTIONS  DE BASE
C                        SUR L ELEMENT
C                       PHI(1,K,J) GRADIENT DANS DIRECTION J
C                        PUR LA FONCTION K
C            FGRAD   :GRADIENT DES FONCTIONS DE BASE AUX POINTS
C                     VITESSES
C            POID    : POIDS DES POINTS D INTEGRATION VITESSES
C
C -------------------------------------------------------------------
C
      DOUBLE PRECISION COEF,CX,CY,CF11,CF12,CF21,CF22,
     +   F11,F12,F21,F22,DET,ADET,G11,G12,G21,G22,XRG,AI11,AI12,AI21,
     +   AI22,AI13,AI23,AI14,AI24,XX1,XX2,XX3,XX4,XXRG,CCAL1,CCAL2
      DOUBLE PRECISION DETC,PHI,FGRAD,POID
      DIMENSION X(4),Y(4),IEPS(2,4),PHI(1,4,3),FGRAD(4,4,3),POID(4)
      DATA PI/3.1415927/
      DATA IEPS/1,1,-1,1,-1,-1,1,-1/
      DATA XAL/.577350269189/
      DETC = 0.D0
      DO 1 I = 1,4
      DO 1 J=1,3
           PHI(1,I,J)=0.
    1 CONTINUE
C                CALCUL DE COEFFICIENTS AUXILIAIRES
      X1 = X(1)
      Y1 = Y(1)
      X2 = X(2)
      Y2 = Y(2)
      X3 = X(3)
      Y3 = Y(3)
      X4 = X(4)
      Y4 = Y(4)
      CX = X1-X2+X3-X4
      CY = Y1-Y2+Y3-Y4
      CF11 = X1-X2-X3+X4
      CF12 = X1+X2-X3-X4
      CF21 = Y1-Y2-Y3+Y4
      CF22 = Y1+Y2-Y3-Y4
C
C     BOUCLE SUR LES POINTS DE GAUSS
C     -------------------------------
      DO 2 IG = 1,4
           XG = XAL*IEPS(1,IG)
           YG = XAL*IEPS(2,IG)
C
C          CALCUL DE F G ET X AU POINT DE GAUSS
C
           F11 = .25*(CF11+CX*YG)
           F12 = .25*(CF12+CX*XG)
           F21 = .25*(CF21+CY*YG)
           F22 = .25*(CF22+CY*XG)
           DET = F11*F22-F12*F21
           ADET = 1./DET
           G11 = F22*ADET
           G12 = -ADET*F12
           G21 = -ADET*F21
           G22 = ADET*F11
           XRG = .25*(X1*(1.+XG)*(1.+YG)+X2*(1.-XG)*(1.+YG)
     +           +X3*(1.-XG)*(1.-YG)+X4*(1.+XG)*(1.-YG))
C
C          CALCUL DE POID ET FGRAD
C
           FGRAD(IG,1,1) = .25*(G11*(1.+YG)+G21*(1.+XG))
           FGRAD(IG,1,2) = .25*(G12*(1.+YG)+G22*(1.+XG))
           FGRAD(IG,2,1) = .25*(-G11*(1.+YG)+G21*(1.-XG))
           FGRAD(IG,2,2) = .25*(-G12*(1.+YG)+G22*(1.-XG))
           FGRAD(IG,3,1) = .25*(-G11*(1.-YG)-G21*(1.-XG))
           FGRAD(IG,3,2) = .25*(-G12*(1.-YG)-G22*(1.-XG))
           FGRAD(IG,4,1) = .25*(G11*(1.-YG)-G21*(1.+XG))
           FGRAD(IG,4,2) = .25*(G12*(1.-YG)-G22*(1.+XG))
           XXRG = 1./XRG
           FGRAD(IG,1,3) = .25*(1.+XG)*(1.+YG)*XXRG
           FGRAD(IG,2,3) = .25*(1.-XG)*(1.+YG)*XXRG
           FGRAD(IG,3,3) = .25*(1.-XG)*(1.-YG)*XXRG
           FGRAD(IG,4,3) = .25*(1.+XG)*(1.-YG)*XXRG
           POID(IG) = DET*XRG*2.*PI
    2 CONTINUE
C
C               CALCUL DE DETC ET DE PHI
C
      DO 3 IG=1,4
           DETC=DETC+POID(IG)
           DO 30 I=1,4
           DO 30 J=1,3
   30      PHI(1,I,J)=PHI(1,I,J)+FGRAD(IG,I,J)*POID(IG)
    3 CONTINUE
      DO 4 I=1,4
      DO 4 J=1,3
    4 PHI(1,I,J)=PHI(1,I,J)/DETC
      END
