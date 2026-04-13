        SUBROUTINE GRAB7P(X,Y,Z,PHI,DETC,POID,FGRAD)
C ***************************************************
C *        SOUS-PROGRAMME GRAB7P                        *
C *    CONSTRUIRE LES GRADIENTS  DES FONCTIONS*
C *    DE BASE POUR LE TRIANGLE DE RUAS A 7 NOEUDS DANS  *
C *    UN PROBLEME PLAN                                  *
C *                                                 *
C ***************************************************
C ...................................................................
C      APPELE PAR COTAE POUR LE TRIANGLE TRIA7NOE
C ********************************************************************
C
C    PARAMETRES D ENTREE :
C    -------------------
C       X(3),Y(3)    :  COORDONNEES DES SOMMETS
C
C    LES SORTIES :
C    -----------
C   PHI        : GRADIENTS DES FONCTIONS DE BASE AUX POINTS PRESSIONS
C  PHI(L,K,J) GRADIENT DANS DIRECTION J AU POINT L POUR LA FONCTION K
C   DETC  : POIDS DES POINTS PRESSIONS
C   FGRAD      : GRADIENTS DES FONCTIONS DE BASE AUX POINTS VITESSES
C   POID       : POIDS DES POINTS VITESSES
C -------------------------------------------------------------------
C
        DOUBLE PRECISION PHI,FGRAD,DETC,POID,C3,B1,B2,B3,S,SS,X1,Y1
        DIMENSION PHI(3,7,2),FGRAD(9,7,2),DETC(3),POID(9)
     +      ,B1(2),B2(2),B3(2),X1(7),Y1(7),X(3),Y(3),N(4,3)
        DATA N/1,2,7,4,2,3,7,5,3,1,7,6/
C
C              CALCUL DES COORDONNES DES NOEUDS
C
       C3=1./3.
       X1(7)=(X(1)+X(2)+X(3))*C3
       Y1(7)=(Y(1)+Y(2)+Y(3))*C3
       DO 100 I=1,3
               X1(I)=X(I)
  100  Y1(I)=Y(I)
C
C     ****************
C     *INITIALISATION*
C     ****************
C
        DO 1 K=1,2
        DO 1 J=1,7
             DO 10 L = 1,3
   10        PHI(L,J,K)=0.
             DO 11 L = 1,9
   11        FGRAD(L,J,K)=0.
    1  CONTINUE
C
C     ******************************
C     *BOUCLE SUR LES SOUS-ELEMENTS*
C     ******************************
C
      DO 2 NP=1,3
           I=N(1,NP)
           J=N(2,NP)
           K=N(3,NP)
               M=N(4,NP)
C
C          CALCUL DES GRADIENTS BIJ DES COORDONNEES BARYCENTRIQUES
C          ET DE S=2*AIRE DU SOUS ELEMENT
C          -------------------------------------------------------
      S   = (X1(I)-X1(J))*(Y1(I)-Y1(K))-(X1(I)-X1(K))*(Y1(I)-Y1(J))
      SS  = 1./S
      B1(1)= (Y1(J)-Y1(K))*SS
      B2(1)= (Y1(K)-Y1(I))*SS
      B3(1)= (Y1(I)-Y1(J))*SS
      B1(2)= (X1(K)-X1(J))*SS
      B2(2)= (X1(I)-X1(K))*SS
      B3(2)= (X1(J)-X1(I))*SS
C
C          CALCUL DE DETC(INTEGRATION A 1 POINT)
C          -------------------------------------
           DETC(NP)=S*.5
C
C          CALCUL DE PHIJ(NP,I),I=1,3
C          INTEGRATION A 1 POINT
C          ---------------------------
         DO 20 LL=1,2
               PHI(NP,M,LL)=4.*C3*(B1(LL)+B2(LL))
               PHI(NP,I,LL)=B1(LL)-.5*PHI(NP,M,LL)
               PHI(NP,J,LL)=B2(LL)-.5*PHI(NP,M,LL)
               PHI(NP,K,LL)=B3(LL)
   20    CONTINUE
C                CALCUL DE POID ET FGRAD(3 POINTS D'INTEGRATION)
C                -----------------------------------------------
          DO 21 LL=1,2
                 FGRAD(3*NP-2,M,LL)=2.*B1(LL)
                 FGRAD(3*NP-1,M,LL)=2.*B2(LL)
                 FGRAD(3*NP,M,LL)=2.*(B1(LL)+B2(LL))
                 DO 210 NPL=1,3
          FGRAD(3*NP-3+NPL,I,LL)=B1(LL)-.5*FGRAD(3*NP-3+NPL,M,LL)
        FGRAD(3*NP-3+NPL,J,LL)=B2(LL)-.5*FGRAD(3*NP-3+NPL,M,LL)
        FGRAD(3*NP-3+NPL,K,LL)=B3(LL)
  210            CONTINUE
   21     CONTINUE
          POID(3*NP-2)=S*.5*C3
          POID(3*NP-1) = S*.5*C3
          POID(3*NP)   = S*.5*C3
    2          CONTINUE
      END
