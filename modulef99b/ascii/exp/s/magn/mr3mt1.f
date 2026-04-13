      SUBROUTINE MR3MT1(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,Z,AE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCULE LA MATRICE ELEMENTAIRE DE RIGIDITE POUR UN PROBLEME
C  ---   AUX VALEURS PROPRES EN FORMULATION MIXTE , ELEMENT TETR 3MT1
C  PARAMETRES D'ENTREE :  VOIR TR2P1D
C  -------------------
C  PARAMETRE RESULTAT :
C  ------------------
C  AE : MATRICE ELEMENTAIRE DE RIGIDITE
C       SEULE LA PARTIE SUPERIEURE EST STOCKEE,SOUS FORME D UN TABLEAU
C       NUMEROTE DE GAUCHE A DROITE,DE HAUT EN BAS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : TOUZE         L.A.L. ORSAY
C  ...................................................................
      INTEGER  NOCAL,NOTEL(*),NMMAST,NTYTA,NINDI,NSTOC,NBREMO
      INTEGER  INDICV,INDICS,INDICA,INDICP,NWW,I,J,K
      REAL X(*),Y(*),Z(*),XX,YY,ZZ,DD,D,SENS,AA(21),AE(*)
      COMMON/THELA0/INDICV,INDICS,INDICA,INDICP,XX(6),YY(6),
     +    ZZ(6),DD(6),D,SENS(6),NWW(989)
C
      CALL TYPMOT(2,NBREMO)
      NMMAST = 21*NBREMO
      NSTOC  = 1
      IF ( NOCAL .LE. 1 ) THEN
         NTYTA  = 2
         NINDI  = 1
         RETURN
      END IF
      IF (INDICS.LE.0) THEN
C -- CALCUL DU SENS DES ARETES
         CALL SGNARE(X,Y,Z,XX,YY,ZZ,SENS)
         XX(3) = -XX(3)
         YY(3) = -YY(3)
         ZZ(3) = -ZZ(3)
C
C -- CALCUL DU JACOBIEN
         D = XX(1)*YY(3)*ZZ(4) - XX(1)*ZZ(3)*YY(4)
     +      +ZZ(3)*YY(1)*XX(4) - YY(1)*XX(3)*ZZ(4)
     +      +ZZ(1)*XX(3)*YY(4) - ZZ(1)*XX(4)*YY(3)
         D = ABS(D)
C
C -- CALCUL DE [DFT]*[DF]
         DD(1) =  XX(1)*XX(1)+YY(1)*YY(1)+ZZ(1)*ZZ(1)
         DD(2) =  XX(1)*XX(3)+YY(1)*YY(3)+ZZ(1)*ZZ(3)
         DD(3) =  XX(3)*XX(3)+YY(3)*YY(3)+ZZ(3)*ZZ(3)
         DD(4) =  XX(1)*XX(4)+YY(1)*YY(4)+ZZ(1)*ZZ(4)
         DD(5) =  XX(3)*XX(4)+YY(3)*YY(4)+ZZ(3)*ZZ(4)
         DD(6) =  XX(4)*XX(4)+YY(4)*YY(4)+ZZ(4)*ZZ(4)
         INDICS = 1
      ENDIF
C
C -- CALCUL DE AE(I)
      DO 1 I=1,21
        AA(I) = 0.
1     CONTINUE
      AA(1)  = 4.*( DD(3)-2.*DD(5)+DD(6) )
      AA(2)  = 4.*( DD(6)-DD(5) )
      AA(3)  = 4.*  DD(6)
      AA(4)  = 4.*( DD(2)-DD(5)-DD(4)+DD(6) )
      AA(5)  = 4.*( DD(6)-DD(4) )
      AA(6)  = 4.*( DD(1)-2.*DD(4)+DD(6) )
      AA(7)  = 4.*( DD(2)-DD(3)-DD(4)+DD(5) )
      AA(8)  = 4.*( DD(5)-DD(4) )
      AA(9)  = 4.*( DD(1)-DD(2)-DD(4)+DD(5) )
      AA(10) = 4.*( DD(1)-2.*DD(2)+DD(3) )
      AA(11) = 4.*( DD(3)-DD(5) )
      AA(12) = -4.* DD(5)
      AA(13) = 4.*( DD(2)-DD(5) )
      AA(14) = 4.*( DD(2)-DD(3) )
      AA(15) = 4.*  DD(3)
      AA(16) = 4.*( DD(4)-DD(2) )
      AA(17) = 4.*  DD(4)
      AA(18) = 4.*( DD(4)-DD(1) )
      AA(19) = 4.*( DD(2)-DD(1) )
      AA(20) = -4.* DD(2)
      AA(21) = 4.*  DD(1)
C
      DO 2 I=1,6
       DO 3 J=I,6
         K=(J-1)*J/2+I
         AE(K) = AA(K)*SENS(I)*SENS(J)/(6.*D)
    3  CONTINUE
    2 CONTINUE
      RETURN
      END
