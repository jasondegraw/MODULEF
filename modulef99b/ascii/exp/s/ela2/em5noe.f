       SUBROUTINE EM5NOE(NOCAL,NOTEL,NMAST,NTYTA,NINDI,NSTOC,NDSDE,
     +         X1,Y1,SURFAC,LSURFA,COEF)
C **********************************************************
C
C        SOUS-PROGRAMME EM5NOE
C
C **********************************************************
C
C    BUT : CREATION DES MATRICES ELEMENTAIRES MASSE
C           POUR L ELEMENT QUADRILATERAL A 4 SOUS TRIANGLES
C          EN CROIX
C              ---   VERSION PLANE  ---
C ...................................................................
C     PROGRAMMEUR PATRICK LE TALLEC
C -------------------------------------------------------------------
C
C    PARAMETRES ENTREE :
C    -----------------
C       X1(4),Y1(4) : COORDONNEES DES SOMMETS
C         SURFAC(1) : MASSE VOLUMIQUE
C         NDSDE     : NUMERO DE SOUS DOMAINE
C         NOTEL     : OPTION DE TRAITEMENT(>20 SI SPROTC)
C    PARAMETRES DE SORTIE :
C    ---------------------
C       COEF(55)    : DEMI-MATRICE SUPERIEURE
C -------------------------------------------------------------------
C
         DOUBLE PRECISION SS,DIV1,COEF,X,Y,S,X31,Y31,X42,Y42,SURFAC
       DIMENSION N(3,4),SURFAC(*),NOTEL(*),
     +          X(5),Y(5),X1(*),Y1(*),COEF( *)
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
           LSURFA = NBREMO
           RETURN
      ELSE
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
C     ****************
C     *INITIALISATION*
C     ****************
C
      DO 1 IJ=1,55
    1 COEF(IJ)=0.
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
C          ET DE S=2*AIRE DU SOUS ELEMENT
C          -------------------------------------------------------
      S   = (X(I)-X(J))*(Y(I)-Y(K))-(X(I)-X(K))*(Y(I)-Y(J))
      IF(ABS(NOTEL(1)).LT.20) THEN
           SS  = S*SURFAC(1)/24.
      ELSE
           X11=(X(I)+X(J)+X(K))*0.333333
           Y11=(Y(I)+Y(J)+Y(K))*0.333333
           Z11=0.
           LVAL=1
           CALL SPROTC(NDSDE,X11,Y11,Z11,LVAL,LVAL,SS)
           SS=S*SS/24.
      END IF
C
C                       ACTUALISATION DE LA MATRICE
             DO 101 K=1,2
             DO 102 I=1,3
                  NI=N(I,NP)*2-2+K
                  DO 103 J=1,3
                       NJ=N(J,NP)*2-2+K
                       IF(NJ.LE.NI) THEN
                            IJ=(NI-1)*NI/2+NJ
                            COEF(IJ)=COEF(IJ)+SS
                            IF(NJ.EQ.NI)COEF(IJ)=COEF(IJ)+SS
                       END IF
  103             CONTINUE
  102       CONTINUE
  101       CONTINUE
   10      CONTINUE
           END IF
      END
