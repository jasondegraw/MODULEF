      SUBROUTINE MM3MT1(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,Z,AE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCULE LA MATRICE ELEMENTAIRE DE MASSE POUR UN PROBLEME AUX
C  ---   VALEURS PROPRES EN FORMULATION MIXTE , ELEMENT TETR 3MT1
C  PARAMETRES D'ENTREE :  VOIR TR2P1D
C  -------------------
C  PARAMETRE RESULTAT :
C  ------------------
C  AE : MATRICE ELEMENTAIRE DE MASSE
C       SEULE LA PARTIE SUPERIEURE EST STOCKEE,SOUS FORME D UN TABLEAU
C       NUMEROTE DE GAUCHE A DROITE,DE HAUT EN BAS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : TOUZE             L.A.L  ORSAY
C  ...................................................................
      INTEGER  NOCAL,NOTEL(*),NMMAST,NTYTA,NINDI,NSTOC,NBREMO
      INTEGER  INDICV,INDICS,INDICA,INDICP,NWW,I,J,K
      REAL X(*),Y(*),Z(*),XX,YY,ZZ,DD,D,SENS,ADJ(6),AA(21),AE(*)
      COMMON/THELA0/INDICV,INDICS,INDICA,INDICP,XX(6),YY(6),
     *    ZZ(6),DD(6),D,SENS(6),NWW(989)
C
      CALL TYPMOT(2,NBREMO)
      NMMAST = 21*NBREMO
      NSTOC  = 1
      IF ( NOCAL .LE. 1 ) THEN
         NTYTA  = 2
         NINDI  = 1
         RETURN
      END IF
C -- CALCUL DU SENS DES ARETES
      CALL SGNARE(X,Y,Z,XX,YY,ZZ,SENS)
      XX(3) = -XX(3)
      YY(3) = -YY(3)
      ZZ(3) = -ZZ(3)
C
C -- CALCUL DU JACOBIEN
      D = XX(1)*YY(3)*ZZ(4) - XX(1)*ZZ(3)*YY(4)
     *    +ZZ(3)*YY(1)*XX(4) - YY(1)*XX(3)*ZZ(4)
     *    +ZZ(1)*XX(3)*YY(4) - ZZ(1)*XX(4)*YY(3)
      D = ABS(D)
C
C -- CALCUL DE [DFT]*[DF]
      DD(1) =  XX(1)*XX(1)+YY(1)*YY(1)+ZZ(1)*ZZ(1)
      DD(2) =  XX(1)*XX(3)+YY(1)*YY(3)+ZZ(1)*ZZ(3)
      DD(3) =  XX(3)*XX(3)+YY(3)*YY(3)+ZZ(3)*ZZ(3)
      DD(4) =  XX(1)*XX(4)+YY(1)*YY(4)+ZZ(1)*ZZ(4)
      DD(5) =  XX(3)*XX(4)+YY(3)*YY(4)+ZZ(3)*ZZ(4)
      DD(6) =  XX(4)*XX(4)+YY(4)*YY(4)+ZZ(4)*ZZ(4)
C
C -- CALCUL DE L'ADJUGUE DE [DFT]*[DF]
      ADJ(1) = DD(3)*DD(6) - DD(5)*DD(5)
      ADJ(2) = DD(4)*DD(5) - DD(2)*DD(6)
      ADJ(3) = DD(1)*DD(6) - DD(4)*DD(4)
      ADJ(4) = DD(2)*DD(5) - DD(4)*DD(3)
      ADJ(5) = DD(2)*DD(4) - DD(5)*DD(1)
      ADJ(6) = DD(1)*DD(3) - DD(2)*DD(2)
C
C -- CALCUL DE AE(I)
      DO 1 I=1,21
        AA(I) = 0.
1     CONTINUE
      AA(1) = (ADJ(1)+ADJ(2)+ADJ(4))/20.
     *        +(ADJ(3)+2.*ADJ(5)+ADJ(6))/60.
      AA(2) = (-2.*ADJ(1)+2.*ADJ(2)-ADJ(4))/120.
     *        +(2.*ADJ(3)+2.*ADJ(5))/120.
      AA(3) = (ADJ(1)-ADJ(2)+ADJ(3))/60.
      AA(4) = -(2.*ADJ(1)+6.*ADJ(2)+3.*ADJ(4))/120.
     *        -(2.*ADJ(3)+3.*ADJ(5)+ADJ(6))/120.
      AA(5) = (2.*ADJ(1)+2.*ADJ(4)+2.*ADJ(2))/120.
     *        +(-2.*ADJ(3)-ADJ(5))/120.
      AA(6) = (ADJ(1)+2.*ADJ(4)+ADJ(6))/60.
     *        +(3.*ADJ(2)+3.*ADJ(5)+3.*ADJ(3))/60.
      AA(7) = (2.*ADJ(1)+3.*ADJ(2)+6.*ADJ(4))/120.
     *        +(ADJ(3)+3.*ADJ(5)+2.*ADJ(6))/120.
      AA(8) = (-ADJ(1)-2.*ADJ(4)+ADJ(3)+2.*ADJ(5))/120.
      AA(9) = -(ADJ(1)+3.*ADJ(2)+3.*ADJ(4))/120.
     *        -(2.*ADJ(3)+6.*ADJ(5)+2.*ADJ(6))/120.
      AA(10) = (ADJ(1)+2.*ADJ(2)+ADJ(3))/60.
     *         +(ADJ(4)+ADJ(5)+ADJ(6))/20.
      AA(11) = (-2.*ADJ(1)-ADJ(2)+2.*ADJ(4))/120.
     *         +(2.*ADJ(5)+2.*ADJ(6))/120.
      AA(12) = (ADJ(1)-ADJ(2)-ADJ(4)+2.*ADJ(5))/120.
      AA(13) = (ADJ(1)+2.*ADJ(2)-2.*ADJ(5)-ADJ(6))/120.
      AA(14) = (-2.*ADJ(1)-2.*ADJ(2)-2.*ADJ(4)+ADJ(5)+2.*ADJ(6))/120.
      AA(15) = (ADJ(1)-ADJ(4)+ADJ(6))/60.
      AA(16) = (-2.*ADJ(2)+2.*ADJ(4)-ADJ(3)+ADJ(6))/120.
      AA(17) = (ADJ(2)-2.*ADJ(4)-ADJ(3)+ADJ(5))/120.
      AA(18) = (ADJ(2)-2.*ADJ(4)+2.*ADJ(3)-2.*ADJ(5)-2.*ADJ(6))/120.
      AA(19) = (-2.*ADJ(2)+ADJ(4)-2.*ADJ(3)-2.*ADJ(5)+2.*ADJ(6))/120.
      AA(20) = (2.*ADJ(2)-ADJ(4)-ADJ(5)+ADJ(6))/120.
      AA(21) = (ADJ(3)-ADJ(5)+ADJ(6))/60.
C
      DO 2 I=1,6
       DO 3 J=I,6
         K=(J-1)*J/2+I
         AE(K) = AA(K)*SENS(I)*SENS(J)/D
    3  CONTINUE
    2 CONTINUE
      RETURN
      END
