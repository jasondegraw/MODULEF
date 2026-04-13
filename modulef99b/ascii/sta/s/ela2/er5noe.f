       SUBROUTINE ER5NOE(NOCAL,NOTEL,NMAST,NTYTA,NINDI,NSTOC,NDSDE,
     +                   X1,Y1,SURFAC,LSURFA,COEF)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CREATION DES MATRICES ELEMENTAIRES RAIDEUR POUR L ELEMENT
C  ---   QUADRILATERAL A 4 SOUS TRIANGLES EN CROIX
C              ---   VERSION PLANE  ---
C  ON DISTINGUE DEUX CAS SUIVANT QUE SURFA(2) EST PROCHE DE .5 EN
C  DEFORMATIONS PLANES (CAS INCOMPRESSIBLE) OU NON (CAS COMPRESSIBLE)
C  1) CAS COMPRESSIBLE
C     A(I,J) = 2.*E1 * D(I).D(J)
C            + RR*2.* DIV(D(I))*DIV(D(J))
C  2) CAS INCOMPRESSIBLE
C     A(I,J) = 2.*E1 *( (D(I)-.5*TR(D(I))*ID) * (D(J)-.5*TR(D(J))*ID )
C            + RR*2. * DIV(D(I))*DIV(D(J))
C  PARAMETRES ENTREE :
C     X1(4),Y1(4) : COORDONNEES DES SOMMETS
C     SURFAC(1),SURFAC(2): MODULES DE YOUNG ET DE POISSON
C     NDSDE : NUMERO DU SOUS DOMAINE
C     NOTEL : OPTION DE TRAITEMENT
C  PARAMETRES DE SORTIE :
C     COEF(55)    : DEMI-MATRICE SUPERIEURE
C ....................................................................
C  PROGRAMMEUR PATRICK LE TALLEC
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DOUBLE PRECISION SS,DIV1,COEF,RR,E1,X,Y,BI1,BI2,D11,D22,D12,
     +                 DIV,S,B11,B12,X31,Y31,X42,Y42,SURFAC,SURFA
       DIMENSION N(3,4),SURFAC(*),NOTEL(*),SURFA(2),
     +          X(5),Y(5),X1(*),Y1(*),COEF( *),DIV(10),D11(10),
     +          D12(10),D22(10),BI1(3),BI2(3)
         LOGICAL ICOMP
      DATA N/1,2,5,2,3,5,3,4,5,4,1,5/
C                INITIALISATION
C                --------------
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMAST=55*NBREMO
      NSTOC=1
      IF(NOCAL.EQ.1)THEN
         NINDI = 1
         LSURFA = 6*NBREMO
         RETURN
      ELSE
         IF(ABS(NOTEL(1)).LT.20) THEN
              IF(NOTEL(1).NE.1.AND.NOTEL(1).NE.2) RETURN
              SURFA(1)=SURFAC(1)
              SURFA(2)=SURFAC(2)
        ELSE
              IF(NOTEL(1).NE.21.AND.NOTEL(1).NE.22) RETURN
              X11=(X1(1)+X1(2)+X1(3)+X1(4))*.25
              Y11=(Y1(1)+Y1(2)+Y1(3)+Y1(4))*.25
              Z11=0.
              LVAL=2
              NCOMP=1
              CALL SPELAS(NDSDE,X11,Y11,Z11,LVAL,NCOMP,SURFA)
        ENDIF
        E1 = SURFA(1)*.5D0/(1.D0+SURFA(2))
        ICOMP=.TRUE.
         IF(NOTEL(1).EQ.2.OR.NOTEL(1).EQ.22) THEN
              SS=1.D0-2.D0*SURFA(2)
              IF(ABS(SS) .LT. 0.1)ICOMP=.FALSE.
              RR=E1*.5D0/SS
              IF(ICOMP)RR=RR*2.D0*SURFA(2)
         ELSE
             RR = E1*SURFA(2)/(1.D0-SURFA(2))
         ENDIF
C
C     CALCUL DES COORDONNEES DES NOEUDS
C     ---------------------------------
      DO 2 I=1,4
           X(I)=X1(I)
    2 Y(I)=Y1(I)
      X31=X(3)-X(1)
      Y31=Y(3)-Y(1)
      X42=X(4)-X(2)
      Y42=Y(4)-Y(2)
      DIV1=1.D0/(Y31*X42-Y42*X31)
      X(5)=(X(1)*Y31*X42-X(2)*Y42*X31+(Y(2)-Y(1))*X31*X42)*DIV1
      Y(5)=(Y(2)*Y31*X42-Y(1)*Y42*X31-(X(2)-X(1))*Y31*Y42)*DIV1
C
C     ****************
C     *INITIALISATION*
C     ****************
C
      DO 1 IJ=1,55
    1 COEF(IJ)=0.D0
C
C     ******************************
C     *BOUCLE SUR LES SOUS-ELEMENTS*
C     ******************************
C
      DO 10 NP=1,4
           DO 100 I1=1,10
                DIV(I1)=0.D0
                D11(I1)=0.D0
                D12(I1)=0.D0
  100      D22(I1)=0.D0
           I=N(1,NP)
           J=N(2,NP)
           K=N(3,NP)
C
C          CALCUL DES GRADIENTS BIJ DES COORDONNEES BARYCENTRIQUES
C          ET DE S=2*AIRE DU SOUS ELEMENT
C          -------------------------------------------------------
      S   = (X(I)-X(J))*(Y(I)-Y(K))-(X(I)-X(K))*(Y(I)-Y(J))
      SS  = 1.D0/S
      BI1(1) = (Y(J)-Y(K))*SS
      BI1(2) = (Y(K)-Y(I))*SS
      BI1(3) = (Y(I)-Y(J))*SS
      BI2(1) = (X(K)-X(J))*SS
      BI2(2) = (X(I)-X(K))*SS
      BI2(3) = (X(J)-X(I))*SS
C
C                       ACTUALISATION DE LA MATRICE
           DO 101 II=1,3
                I1=2*N(II,NP)-1
                I2=I1+1
                B11=BI1(II)*.5D0
                B12=BI2(II)*.5D0
C                D11(I1)=B11
                D12(I1)=B12
C                D22(I1)=-B11
                DIV(I1)=B11*2.D0
C                D11(I2)=-B12
                D12(I2)=B11
C                D22(I2)=B12
                DIV(I2)=B12*2.D0
                IF(ICOMP) THEN
                        D11(I1)=B11*2.D0
                        D22(I2)=B12*2.D0
                ELSE
                        D11(I1)=B11
                        D22(I1)=-B11
                        D11(I2)=-B12
                        D22(I2)=B12
               END IF
  101      CONTINUE
           DO 102 I=1,10
           DO 102 J=1,I
                IJ=(I-1)*I/2+J
             COEF(IJ)=COEF(IJ)+E1*S*(D11(I)*D11(J)+2.D0*D12(I)*D12(J)
     +                   +D22(I)*D22(J))+RR*S*DIV(I)*DIV(J)
  102      CONTINUE
   10      CONTINUE
           END IF
      END
