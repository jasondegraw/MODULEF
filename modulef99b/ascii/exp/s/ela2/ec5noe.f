      SUBROUTINE EC5NOE(NOCAL,NOTEL,NMAST,NTYTA,NINDI,NSTOC,NDSDE,X1,
     +                 Y1,SURFAC,LSURFA,NSIGMA,SIGMAE,DSIGMA)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DU TABLEAU DES CONTRAINTES ELEMENTAIRES AU CENTRE DE
C  ---   L ELEMENT PAR LA FORMULE :
C             SIGMA(I)=2.*E1*(D(I)-.5*TR(D)*ID)+2.*RR*TR(D)*ID
C        POUR L ELEMENT QUADRILATERAL A 4 SOUS TRIANGLES EN CROIX
C              ---   VERSION PLANE  ---
C  N' EST ECRIT CI DESSOUS QUE LA PARTIE DE CALCUL DES CONTRAINTES
C  ELASTIQUES POUR UN MATERIAU HOMOGENE POUR L'OPTION NTHELA=0
C  MANQUE: (1)   LE TRAITEMENT DES OPTIONS NTHELA DIFFERENTES DE ZERO
C          (2)   LE CALCUL POUR DES MATERIAUX NON HOMOGENES
C  PARAMETRES ENTREE
C  -----------------
C       NOTAL :     NUMERO D'APPEL : 1 INITIALISATION
C                                    2 CALCUL EFFECTIF
C       NOTEL          :     TABLEAU DE L'OPTION DE TRAITEMENT
C       NDSDE          :     NOMBRE DE SOUS DOMAINES
C       X1(4) , Y(4)   :     COORDONNEES DES SOMMETS
C       SURFAC(LSURFA) : TABLEAU DES COEFFICIENTS D'YOUNG ET POISSON
C  PARAMETRES DE SORTIE :
C  --------------------
C     NMAST,NTYTA,NINDI : NOMBRE DE MOTS,TYPE,CODE DE STOCKAGE DE DSIGMA
C     NSIGMA : TABLEAU ENTIER DECRIVANT LES DEUX AUTRES PARTIES
C     SIGMAE : TABLEAU SIMPLE PRECISION DES COORDONNEES POINTS DE CALCUL
C     DSIGMA : TABLEAU DOUBLE PRECISION CONTENANT LS CONTRAINTES
C              ELEMENTAIRES DANS L'ORDRE SXX,SYY,SXY POUR CHAQUE
C              POINTS DE CALCUL
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PATRICK LE TALLEC : LCPC(1986)
C ....................................................................
      REAL X1(*),Y1(*)
      DOUBLE PRECISION SS,DIV1,RR,E1,X,Y,BI1,BI2,D11,D22,D12,
     +        SURFA,DIV,S,B11,B12,X31,Y31,X42,SURFAC,DSIGMA
       DIMENSION N(3,4),SURFAC(2),NOTEL(*),SURFA(2),
     +          X(5),Y(5),DSIGMA(3,10),DIV(10),D11(10),
     +          D12(10),D22(10),BI1(3),BI2(3),NSIGMA(10),
     +          SIGMAE(2)
      DATA N/1,2,5,2,3,5,3,4,5,4,1,5/
C                INITIALISATION
C                --------------
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMAST = 12 + 30*NBREMO
      NSTOC = -1
      IF(NOCAL-1)5,5,6
    5 NINDI = 1
      LSURFA = 2*NBREMO
      RETURN
    6 CONTINUE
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
        END IF
        E1 = SURFA(1)*.5D0/(1.D0+SURFA(2))
         IF(NOTEL(1).EQ.2.OR.NOTEL(1).EQ.22) THEN
          RR=E1*.5/(1.-2.*SURFA(2))
         ELSE
              RR=E1*.5*(1.+SURFA(2))/(1.-SURFA(2))
         END IF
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
      DIV1=1./(Y31*X42-Y42*X31)
      X(5)=(X(1)*Y31*X42-X(2)*Y42*X31+(Y(2)-Y(1))*X31*X42)*DIV1
      Y(5)=(Y(2)*Y31*X42-Y(1)*Y42*X31-(X(2)-X(1))*Y31*Y42)*DIV1
C
C     INITIALISATION
C
            DIV1=0.
           DO 100 I1=1,10
                DIV(I1)=0.
                D11(I1)=0.
                D12(I1)=0.
  100      D22(I1)=0.
C
C     BOUCLE SUR LES SOUS-ELEMENTS
C
      DO 10 NP=1,4
           I=N(1,NP)
           J=N(2,NP)
           K=N(3,NP)
C
C      CALCUL DES GRADIENTS BIJ DES COORDONNEES BARYCENTRIQUES
C      ET DE S=2*AIRE DU SOUS ELEMENT
C
      S   = (X(I)-X(J))*(Y(I)-Y(K))-(X(I)-X(K))*(Y(I)-Y(J))
      BI1(1) = (Y(J)-Y(K))
      BI1(2) = (Y(K)-Y(I))
      BI1(3) = (Y(I)-Y(J))
      BI2(1) = (X(K)-X(J))
      BI2(2) = (X(I)-X(K))
      BI2(3) = (X(J)-X(I))
C
C                       ACTUALISATION DES DEFORMATIONS
          DIV1 = DIV1 + S
           DO 101 II=1,3
                I1=2*N(II,NP)-1
                I2=I1+1
                B11=BI1(II)*.5
                B12=BI2(II)*.5
                D11(I1)=D11(I1)+B11
                D12(I1)=B12+D12(I1)
                D22(I1)=-B11+D22(I1)
                DIV(I1)=B11*2.+DIV(I1)
                D11(I2)=-B12+D11(I2)
                D12(I2)=B11+D12(I2)
                D22(I2)=B12+D22(I2)
                DIV(I2)=DIV(I2)+B12*2.
  101      CONTINUE
   10      CONTINUE
C
C               CALCUL DE SIGMA AU CENTRE
C              ---------------------------
        DIV1 = 2./DIV1
        DO 102 J=1,10
             DSIGMA(1,J)=(E1*(D11(J))+RR*DIV(J))*DIV1
             DSIGMA(2,J)=E1*D12(J)*DIV1
             DSIGMA(3,J)=(E1*(D22(J))+RR*DIV(J))*DIV1
  102   CONTINUE
C
C REMPLISSAGE TABLEAU CONTRAINTES ELEMNTAIRES
C --- PREMIERE PARTIE DU TABLEAU
C
        NSIGMA(1)=1
        NSIGMA(2)=10
        NSIGMA(3)=12
        NSIGMA(4)=2
        NSIGMA(5)=2
        NSIGMA(6)=1
        NSIGMA(7)=NTYTA
        NSIGMA(8)=3
        NSIGMA(9)=10
        NSIGMA(10)=0
C ---DEUXIEME PARTIE DU TABLEAU
       SIGMAE(1)=X(5)
       SIGMAE(2)=Y(5)
C ---TROISIEME PARTIE DU TABLEAU DANS L'ORDRE SXX,SYY,SXY
C      SIGMA XX => DSIGMA(1,I)
C      SIGMA YY => DSIGMA(2,I)
C      SIGMA XY => DSIGMA(3,I)
       END
