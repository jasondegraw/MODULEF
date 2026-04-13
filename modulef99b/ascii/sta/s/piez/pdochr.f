      SUBROUTINE PDOCHR(C,THETA,PHI)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C            S.P. PDOCHR
C            -------------
C
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT  : CET UTILITAIRE CHANGE DE REPERE LA MATRICE D'ELASTICITE
C  ----   GENERALISE AU PIEZO. 
C
C  PARAMETRES D'ENTREE
C  --------------------
C  C    : LA MATRICE (VOIR XDONVO)
C  THETA, PHI : LES ANGLES D'EULER
C
C  PARAMETRE DE SORTIE  :
C  --------------------
C   C       : MODIFIE
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  TECHSONIC (TEL: 93 74 94 71)        MARS 1994
C ...................................................................
       DOUBLE PRECISION C(9,9),THETA,PHI
       DOUBLE PRECISION CT,ST,CP,SP,PIS180,B(3,3),A(6,6),A1(6,6)
       DOUBLE PRECISION U(6),V(6),AUX(36),CE(21),E(3,6)
       INTEGER I1(6)
       DATA I1/1,3,6,5,4,2/

C---CALCUL DE LA MATRICE DE CHANGEMENT DE BASE
       PIS180 = ASIN(1.D0) / 90.D0
       CT = COS(THETA*PIS180)
       ST = SIN(THETA*PIS180)
       CP = COS(PHI*PIS180)
       SP = SIN(PHI*PIS180)
       B(1,1) = CT*CP
       B(1,2) = -ST
       B(1,3) = CT*SP
       B(2,1) = ST*CP
       B(2,2) = CT
       B(2,3) = ST*SP
       B(3,1) = -SP
       B(3,2) = 0.
       B(3,3) = CP
C---CALCUL DE LA MATRICE DE CHGT DE BASE POUR TENSEURS D'ORDRE 2
       CALL AZEROD(1,1,6,U)   
       DO 10 I=1,6
          U(I1(I)) = 1.D0
          CALL ABTAXD(3,3,B,U,V,AUX,1)
          DO 20 J=1,6
 20          A(J,I) = V(I1(J))
          CALL TABAXD(3,3,B,U,V,AUX,1)
          DO 30 J=1,6
 30          A1(J,I) = V(I1(J))
          U(I1(I)) = 0.D0
 10    CONTINUE      
       DO 15 I=4,6
          DO 15 J=1,3
             A1(I,J) = A1(I,J) * 2.D0
             A1(J,I) = A1(J,I) / 2.D0
 15    CONTINUE

C---CHGT DE BASE DU TENSEUR CE
       II = 0
       DO 40 J=1,6
          DO 40 I=1,J
             II = II + 1
             CE(II) = C(I,J)
 40    CONTINUE
       CALL AB2D(6,6,A,CE,AUX)
       CALL AB4D(6,6,AUX,A1,CE)
       II = 0
       DO 50 J=1,6
          DO 55 I=1,J-1
             II = II + 1
             C(I,J) = CE(II)
             C(J,I) = CE(II)
 55       CONTINUE
          II = II + 1
          C(J,J) = CE(II)
 50    CONTINUE
C---CHGT DE BASE DU TENSEUR EPS
       II = 0
       DO 60 J=1,3
          DO 60 I=1,J
             II = II + 1
             U(II) = C(6+I,6+J)
 60    CONTINUE
       CALL ABTAXD(3,3,B,U,V,AUX,1)
       II = 0
       DO 70 J=1,3
          DO 75 I=1,J-1
             II = II + 1
             C(6+I,6+J) = V(II)
             C(6+J,6+I) = V(II)
 75       CONTINUE
          II = II + 1
          C(6+J,6+J) = V(II)
 70    CONTINUE
C---CHGT DE BASE DU TENSEUR E
       DO 80 I=1,3
          DO 80 J=1,6
 80          E(I,J) = C(6+I,J)
       CALL AB0D(3,3,6,B,E,AUX,1)
       CALL AB0D(3,6,6,AUX,A1,E,1)
       DO 90 I=1,3
          DO 90 J=1,6
             C(6+I,J) = E(I,J)
             C(J,6+I) = E(I,J)
 90    CONTINUE
C
        RETURN
        END
