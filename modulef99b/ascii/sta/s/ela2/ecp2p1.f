       SUBROUTINE ECP2P1(NOCAL,NOTEL,NMAST,NTYTA,NINDI,NSTOC,NDSDE,
     +                   X1,Y1,SURFAC,LSURFA,NSIGMA,SIGMAE,DSIGMA)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CREATION DES CONTRAINTES ELEMENTAIRES POUR L ELEMENT
C  ---   TRIANGULAIRE A 4 SOUS TRIANGLES
C              ---   VERSION PLANE  ---
C         SIGMA(I)=2.*E1*(D(I)-.5*TR(D)*ID)+(2.*RR*TR(D)-P)*ID
C
C  PARAMETRES ENTREE :
C ------------------
C     X1(3),Y1(3) : COORDONNEES DES SOMMETS
C     SURFAC(1),SURFAC(2): MODULES DE VISCOSITE ET DE PENALISATION DE
C                          L'INCOMPRESSIBILITE
C     NDSDE : NUMERO DU SOUS DOMAINE
C     NOTEL : OPTION DE TRAITEMENT
C  PARAMETRES DE SORTIE :
C  --------------------
C     NMAST,NTYTA,NINDI : NOMBRE DE MOTS,TYPE,CODE DE STOCKAGE DE DSIGMA
C     NSIGMA : TABLEAU ENTIER DECRIVANT LES DEUX AUTRES PARTIES
C     SIGMAE : TABLEAU SIMPLE PRECISION DES COORDONNEES POINTS DE CALCUL
C     DSIGMA : TABLEAU DOUBLE PRECISION CONTENANT LS CONTRAINTES
C              ELEMENTAIRES DANS L'ORDRE SXX,SYY,SXY POUR CHAQUE
C              POINTS DE CALCUL
C.......................................................................
      INTEGER P1
      DOUBLE PRECISION SS,DIV1,COEF,RR,E1,X,Y,BI1,BI2,D11,D22,D12,
     +                 DIV,S,B11,B12,SURFAC,SURFA,TAB(3,4),DSIGMA
      DIMENSION N(3,4),NDL1(6,4),SURFAC(*),NOTEL(*),SURFA(2),X(6),
     +           Y(6),X1(*),Y1(*),COEF(120),DIV(6),D11(6),D12(6),
     +           D22(6),BI1(3),BI2(3),NSIGMA(10),SIGMAE(2,*),
     +           DSIGMA(3,15,4)
         LOGICAL ICOMP
      DATA N/1,4,6,2,5,4,3,6,5,4,5,6/
      DATA NDL1/1,2,10,11,14,15,4,5,12,13,10,11,7,8,14,15,
     +           12,13,10,11,12,13,14,15/
      DATA TAB/0.66666,0.166667,0.166667,0.166667,0.66666,0.166667,
     +         0.166667,0.166667,0.666667,0.33333,0.33333,0.33333/
C
C
C                INITIALISATION
C                --------------
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NPOIN=4
      NTDL=15
      NMAST=10+8+3*NBREMO*NPOIN*NTDL
      NSTOC=-1
      IF(NOCAL.EQ.1)THEN
          NINDI = 1
          LSURFA = 2*NBREMO
          RETURN
      ELSE
        IF(ABS(NOTEL(1)).LT.20) THEN
              IF(NOTEL(1).NE.1.AND.NOTEL(1).NE.2) RETURN
              SURFA(1)=SURFAC(1)
              SURFA(2)=SURFAC(2)
        ELSE
              IF(NOTEL(1).NE.21.AND.NOTEL(1).NE.22) RETURN
              X11=(X1(1)+X1(2)+X1(3))*.33333
              Y11=(Y1(1)+Y1(2)+Y1(3))*.33333
              Z11=0.
              LVAL=2
              NCOMP=1
              CALL SPELAS(NDSDE,X11,Y11,Z11,LVAL,NCOMP,SURFA)
        ENDIF
      ENDIF
      E1 = SURFA(1)
      RR = SURFA(2)
C
C     CALCUL DES COORDONNEES DES NOEUDS
C     ---------------------------------
      DO 2 I=1,3
           X(I)=X1(I)
    2 Y(I)=Y1(I)
      X(4)=(X(1)+X(2))*.5
      Y(4)=(Y(1)+Y(2))*.5
      X(5)=(X(2)+X(3))*.5
      Y(5)=(Y(2)+Y(3))*.5
      X(6)=(X(3)+X(1))*.5
      Y(6)=(Y(3)+Y(1))*.5
C
C     ****************
C     *INITIALISATION*
C     ****************
C
      DO 1 IJ1=1,3
      DO 1 I=1,NTDL
      DO 1 NP=1,NPOIN
    1 DSIGMA(IJ1,I,NP)=0.
C
C     ******************************
C     *BOUCLE SUR LES SOUS-ELEMENTS*
C     ******************************
C
      DO 10 NP=1,4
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
C          ACTUALISATION DES DEFORMATIONS
C          ------------------------------
           DO 101 II=1,3
                I1=2*II-1
                I2=I1+1
                B11=BI1(II)*.5D0
                B12=BI2(II)*.5D0
                D12(I1)=B12
                DIV(I1)=B11*2.D0
                D12(I2)=B11
                DIV(I2)=B12*2.D0
                D11(I1)=B11
                D22(I1)=-B11
                D11(I2)=-B12
                D22(I2)=B12
  101      CONTINUE
C
C             CALCUL DE SIGMA
C             ---------------
           DO 102 I=1,6
              NDL1I=NDL1(I,NP)
              DSIGMA(1,NDL1I,NP)=2.*E1*D11(I)+2.*RR*DIV(I)
              DSIGMA(2,NDL1I,NP)=2.*E1*D22(I)+2.*RR*DIV(I)
              DSIGMA(3,NDL1I,NP)=2.*E1*D12(I)
              DO 104 P1=1,3
                 NDL1P=3*P1
                 DSIGMA(1,NDL1P,NP)=-TAB(P1,NP)
                 DSIGMA(2,NDL1P,NP)=-TAB(P1,NP)
  104         CONTINUE
  102      CONTINUE
   10 CONTINUE
C
C REMPLISSAGE TABLEAU CONTRAINTES ELEMNTAIRES
C --- PREMIERE PARTIE DU TABLEAU
C
        NSIGMA(1)=1
        NSIGMA(2)=10
        NSIGMA(3)=18
        NSIGMA(4)=2
        NSIGMA(5)=2
        NSIGMA(6)=NPOIN
        NSIGMA(7)=NTYTA
        NSIGMA(8)=3
        NSIGMA(9)=NTDL
        NSIGMA(10)=0
C ---DEUXIEME PARTIE DU TABLEAU
        DO 4 IJ=1,NPOIN
           SIGMAE(1,IJ)=0.
           SIGMAE(2,IJ)=0.
           DO 40 II=1,3
           SIGMAE(1,IJ)=SIGMAE(1,IJ)+X(II)*TAB(II,IJ)
   40      SIGMAE(2,IJ)=SIGMAE(2,IJ)+Y(II)*TAB(II,IJ)
    4 CONTINUE
C ---TROISIEME PARTIE DU TABLEAU DANS L'ORDRE SXX,SYY,SXY
C      SIGMA XX => DSIGMA(1,I,J)
C      SIGMA YY => DSIGMA(2,I,J)
C      SIGMA XY => DSIGMA(3,I,J)
       END
