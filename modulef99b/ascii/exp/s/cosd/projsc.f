         SUBROUTINE PROJSC(X,Y,Z,A,B,C,DIST,X4,Y4,Z4,I,IC,IE)
C --------------------- UTILITAIRE PROJSC ------------------------------
C
C **********************************************************************
C X,Y,Z COORDONNEES
C X,Y,Z : PROJECTION DE X4,Y4,Z4 PERPENDICULAIREMENT
C     AU PLAN X(1),.....,Z(3)
C  I  NUMERO DE LA SOUS DOMAINE COURBE
C  IC  NUMERO DU COTE DE L'ELEMENT IE (=0 SI POINT INTERNE)
C **********************************************************************
C
      DIMENSION FFCO(8)
   13 FORMAT(131('%')/' ERREUR PROJSC : LA PROJECTION SUR LA',
     +       I5,' SURFACE D UN POINT INTERNE A UNE FACE DU',I6,
     +       ' ELEMENT NE PEUT ETRE EFFECTUEE'/
     +' LA DISTANCE ENTRE LA FACE ET LA SURFACE EST SUPERIEURE A LA '/
     +' RACINE CARRE DE LA SURFACE DE LA FACE. REVOYEZ VOS DONNEES'/
     +  131('%'))
   18 FORMAT(131('%')/' ERREUR PROJSC : LA PROJECTION SUR LA',I5,
     +      ' SURFACE D UN POINT SUR LA',I6,'E  ARETE  DU',I6,
     +      ' ELEMENT NE PEUT ETRE EFFECTUEE'/
     +'LA DISTANCE ENTRE LA FACE ET LA SURFACE EST SUPERIEURE A',
     +/,' LA RACINE CARREE DE LA SURFACE  REVOYEZ VOS DONNEES'/131('%'))
 9999 FORMAT(6E15.7)
      EPS    = 1.E-05
      IMP    = IINFO('BAVARD')
      IMPRIM = IINFO('I')
      ITEST  = 0
      X5     = X4
      Y5     = Y4
      Z5     = Z4
      COEF   = 0.5
      DELT1  = COEF*A
      DELT2  = COEF*B
      DELT3  = COEF*C
      DIST   = DELT1*DELT1+DELT2*DELT2+DELT3*DELT3
      X0     = X5+DELT1
      Y0     = Y5+DELT2
      Z0     = Z5+DELT3
      XX1    = X5-DELT1
      YY1    = Y5-DELT2
      ZZ1    = Z5-DELT3
      CALL CALFC(I,X0,Y0,Z0,FFCO)
      F0     = FFCO(1)
      IF (ABS(F0) .LE. EPS) THEN
         X = X0
         Y = Y0
         Z = Z0
         RETURN
      END IF
      CALL CALFC(I,XX1,YY1,ZZ1,FFCO)
      F1     = FFCO(1)
      IF (ABS(F1) .LE. EPS) THEN
         X = XX1
         Y = YY1
         Z = ZZ1
         RETURN
      END IF
      CALL CALFC(I,X5,Y5,Z5,FFCO)
      F      = FFCO(1)
      IF (ABS(F) .LE. EPS) THEN
         X = X5
         Y = Y5
         Z = Z5
         RETURN
      END IF
      IF(IMP.LE.-5) WRITE (IMPRIM,9999) X0,Y0,Z0,XX1,YY1,ZZ1,
     +                     X5,Y5,Z5,F0,F1,F
      IF (F*F0 .LT. 0) THEN
         ITEST = 1
         CALL SECAN3(XX,YY,ZZ,X5,Y5,Z5,F,X0,Y0,Z0,F0,DIST,I,IC,IE)
      END IF
      IF (F*F1 .LT. 0) THEN
         CALL SECAN3(XXX,YYY,ZZZ,X5,Y5,Z5,F,XX1,YY1,ZZ1,F1,DIST,I,IC,IE)
         IF (ITEST .GT. 0) THEN
            A3P   = (XX-X5)**2+(YY-Y5)**2+(ZZ-Z5)**2
            A3P1  = (XXX-X5)**2+(YYY-Y5)**2+(ZZZ-Z5)**2
            IF (A3P .LE. A3P1) THEN
                X = XX
                Y = YY
                Z = ZZ
                RETURN
            ELSE
                X = XXX
                Y = YYY
                Z = ZZZ
                RETURN
            END IF
         ELSE
            X = XXX
            Y = YYY
            Z = ZZZ
            RETURN
         END IF
      ELSE  IF (ITEST .GT. 0) THEN
         X = XX
         Y = YY
         Z = ZZ
         RETURN
      ELSE IF (IC.LT.0) THEN
         WRITE (IMPRIM,13) I,IE
         STOP
      ELSE
         WRITE (IMPRIM,18) I,IC,IE
         STOP
      END IF
      END
