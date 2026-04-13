       SUBROUTINE EMP2P1(NOCAL,NOTEL,NMAST,NTYTA,NINDI,NSTOC,NDSDE,
     +         X1,Y1,SURFAC,LSURFA,COEF)
C **********************************************************
C
C    BUT : CREATION DES MATRICES ELEMENTAIRES MASSE
C           POUR L ELEMENT TRIANGLE A 4 SOUS TRIANGLES
C              ---   VERSION PLANE  ---
C -------------------------------------------------------------------
C
C    PARAMETRES ENTREE :
C    -----------------
C       X1(3),Y1(3) : COORDONNEES DES SOMMETS
C         SURFAC(1) : MASSE VOLUMIQUE
C         NDSDE     : NUMERO DE SOUS DOMAINE
C         NOTEL     : OPTION DE TRAITEMENT(>20 SI SPROTC)
C    PARAMETRES DE SORTIE :
C    ---------------------
C       COEF(120)    : DEMI-MATRICE SUPERIEURE
C -------------------------------------------------------------------
C
      DOUBLE PRECISION SS,COEF,X,Y,S,X31,Y31,X42,Y42,SURFAC,SURFA
      DIMENSION NP(3,4),NDL1(6,4),SURFAC(*),NOTEL(*),SURFA(1),
     +          X(6),Y(6),X1(*),Y1(*),COEF(120)
      DATA NP/1,4,6,2,5,4,3,6,5,4,5,6/
      DATA NDL1/1,2,10,11,14,15,4,5,12,13,10,11,7,8,14,15,
     +           12,13,10,11,12,13,14,15/
C                INITIALISATION
C                --------------
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMAST=120*NBREMO
      NSTOC=1
      IF(NOCAL.EQ.1)THEN
         NINDI = 1
         LSURFA = NBREMO
         RETURN
      ELSE
         IF(ABS(NOTEL(1)).LT.20) THEN
              IF(NOTEL(1).NE.1.AND.NOTEL(1).NE.2) RETURN
              SURFA(1)=SURFAC(1)
        ELSE
              IF(NOTEL(1).NE.21.AND.NOTEL(1).NE.22) RETURN
              X11=(X1(1)+X1(2)+X1(3))*.33333
              Y11=(Y1(1)+Y1(2)+Y1(3))*.33333
              Z11=0.
              LVAL=1
              NCOMP=1
              CALL SPELAS(NDSDE,X11,Y11,Z11,LVAL,NCOMP,SURFA)
        ENDIF
      ENDIF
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
      DO 1 IJ=1,120
    1 COEF(IJ)=0.D0
C
C     ******************************
C     *BOUCLE SUR LES SOUS-ELEMENTS*
C     ******************************
C
      DO 10 N=1,4
           I=NP(1,N)
           J=NP(2,N)
           K=NP(3,N)
C
C          ET DE S=2*AIRE DU SOUS ELEMENT
C          -------------------------------------------------------
      S   = (X(I)-X(J))*(Y(I)-Y(K))-(X(I)-X(K))*(Y(I)-Y(J))
      SS  = S*SURFAC(1)/24.
C
C         ACTUALISATION DE LA MATRICE
C          ----------------------------
             DO 102 K=1,2
             DO 102 II=1,3
                  I=(II-1)*2+K
                  NDL1I=NDL1(I,N)
                  DO 103 JJ=1,3
                     J=(JJ-1)*2+K
                     NDL1J=NDL1(J,N)
                     IF (NDL1J.LT.NDL1I) THEN
                        IJ=(NDL1I-1)*NDL1I/2+NDL1J
                        COEF(IJ)=COEF(IJ)+SS
                     ELSE IF(NDL1J.EQ.NDL1I) THEN
                        IJ=(NDL1I+1)*NDL1I/2
                        COEF(IJ)=COEF(IJ)+2*SS
                     END IF
  103             CONTINUE
  102       CONTINUE
   10      CONTINUE
      END
