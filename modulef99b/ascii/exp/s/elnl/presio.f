      SUBROUTINE PRESIO(M,NREFAC,NTYFAC,NNOFAC,IEAXI,
     +   NDIM,NOE,NNU,U,COOR,R2AUX,FONINT,PRESS)
C      INTEGRATION DES FORCES DE PRESSION SUR LA FACE
C ---------------------------------------------------------
C       DONNEES
C          NREFAC     INT    NUMERO DE REFERENCE DE
C                            LA FACE
C          NTYFAC     INT    NUMERO TYPE DE LA FACE
C          NNOFAC     INT    NBRE NOEUDS DE LA FACE
C          NNU(4)     INT    NUMERO DES NDS DE LA FACE
C          IEAXI      INT    NON NUL SI CALCUL AXISYM
C          NDIM       INT    DIMENSION DE L ESPACE
C          NOE        INT    NBRE DE NOEUDS
C          U(NOE,NDIM) DP    DEPLACEMENTS
C          COOR(NDIM,NOE) SP COORDONNEES
C       DONNEES ACTUALISEES
C           R2AUX(NOE,NDIM) DP SECOND MEMBRE
C       SOUSPROGRAMME A FOURNIR
C           DOUBLE PRECISION PRESS(I,X,Y,Z)=VALEUR DE LA
C                         PRESSION SUR LA REFERENCE I
C ========================================================
C     N.B: POUR L'INSTANT N'EST PROGRAMMEE QUE L'
C         HEXAEDRE Q1 (NTYFAC=4,NDIM=3)
C        ET LE TRIANGLE DE RUAS(NTYFAC=2,NDIM=2)
C           ET LE QUADRILATERE Q1 AXISYM
C =========================================================
C            PATRICK LE TALLEC LCPC DEC 85
C ---------------------------------------------------------
        DIMENSION M(*),NNU(4),IPREC(3),XX(3,4),U(NOE,NDIM),
     +            COOR(NDIM,NOE),R2AUX(NOE,NDIM)
        DOUBLE PRECISION U,R2AUX,SURF,PRESS,PRESSI,XX
        LOGICAL FONINT
        EXTERNAL PRESS
        DATA IPREC/3,1,2/
C
C           CAS DE L'HEXAEDRE Q1 EN 3D
C           ==========================
        IF (NDIM.EQ.3.AND.NTYFAC.EQ.4) THEN
             DO 1 I=1,4
             DO 1 J=1,NDIM
    1        XX(J,I)=COOR(J,NNU(I))+U(NNU(I),J)
             X1=(XX(1,1)+XX(1,2)+XX(1,3)+XX(1,4))*.25
             Y1=(XX(2,1)+XX(2,2)+XX(2,3)+XX(2,4))*.25
             Z1=(XX(3,1)+XX(3,2)+XX(3,3)+XX(3,4))*.25
             IF (FONINT) THEN
                PRESSI=PRESS1(M,NREFAC,X1,Y1,Z1)*.125
             ELSE
                PRESSI=PRESS(NREFAC,X1,Y1,Z1)*.125
             END IF
             DO 2 J=1,NDIM
                 J1=IPREC(J)
                 J2=IPREC(J1)
                 SURF=(XX(J1,2)-XX(J1,1))*(XX(J2,4)-XX(J2,1))
     +               +(XX(J1,4)-XX(J1,3))*(XX(J2,2)-XX(J2,3))
     +               -(XX(J2,2)-XX(J2,1))*(XX(J1,4)-XX(J1,1))
     +               -(XX(J2,4)-XX(J2,3))*(XX(J1,2)-XX(J1,3))
                 DO 20  I=1,4
   20            R2AUX(NNU(I),J)=R2AUX(NNU(I),J)-PRESSI*SURF
    2       CONTINUE
C
C     CAS DU TRIANGLE DE RUAS EN NDIM=2
C     LE TERME P.N EST CALCULE AU MILIEU DE L'ARETE
        ELSE IF(NDIM.EQ.2.AND.NTYFAC.EQ.2) THEN
              DO 3 I=1,3
              DO 3 J=1,NDIM
    3         XX(J,I)=COOR(J,NNU(I))+U(NNU(I),J)
              Z1=0.
              X1=XX(1,3)
              Y1=XX(2,3)
              IF (FONINT) THEN
                 PRESSI=PRESS1(M,NREFAC,X1,Y1,Z1)/6.
              ELSE
                 PRESSI=PRESS(NREFAC,X1,Y1,Z1)/6.
              END IF
              IF(IEAXI.EQ.1)PRESSI=PRESSI*X1*6.283185
              SURF=(XX(2,1)-XX(2,2))*PRESSI
              R2AUX(NNU(1),1)=R2AUX(NNU(1),1) - SURF
              R2AUX(NNU(2),1)=R2AUX(NNU(2),1) - SURF
              R2AUX(NNU(3),1)=R2AUX(NNU(3),1) - SURF*4.
              SURF=(XX(1,2)-XX(1,1))*PRESSI
              R2AUX(NNU(1),2)=R2AUX(NNU(1),2) - SURF
              R2AUX(NNU(2),2)=R2AUX(NNU(2),2) - SURF
              R2AUX(NNU(3),2)=R2AUX(NNU(3),2) - SURF*4.
C
C     CAS DU QUADRILATERE Q1 EN AXISYMETRIQUE OU PLAN
C     LE TERME P.N EST CALCULE AU MILIEU DE L'ARETE
        ELSE IF(NDIM.EQ.2.AND.NTYFAC.EQ.1) THEN
              DO 4 I=1,2
              DO 4 J=1,NDIM
    4         XX(J,I)=COOR(J,NNU(I))+U(NNU(I),J)
              Z1=0.
              X1=(XX(1,1)+XX(1,2))*.5
              Y1=(XX(2,1)+XX(2,2))*.5
              IF (FONINT) THEN
                 PRESSI=PRESS1(M,NREFAC,X1,Y1,Z1)*.5
              ELSE
                 PRESSI=PRESS(NREFAC,X1,Y1,Z1)*.5
              END IF
              IF(IEAXI.EQ.1)PRESSI=PRESSI*X1*6.283185
              SURF=(XX(2,1)-XX(2,2))*PRESSI
              R2AUX(NNU(1),1)=R2AUX(NNU(1),1) - SURF
              R2AUX(NNU(2),1)=R2AUX(NNU(2),1) - SURF
              SURF=(XX(1,2)-XX(1,1))*PRESSI
              R2AUX(NNU(1),2)=R2AUX(NNU(1),2) - SURF
              R2AUX(NNU(2),2)=R2AUX(NNU(2),2) - SURF
        END IF
        END
