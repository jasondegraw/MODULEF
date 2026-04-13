      SUBROUTINE SIGEL6(COORP,VECT,IREF,ITEST,D)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT: CALCULER LA 'DISTANCE' D TELLE QUE
C      FFRON3(IREF,COORP+D*VECT)=0 (METHODE DICOTOMIE)
C      FFRON3(IREF,X,Y,Z) = 0 EQUATION DE L'OBSTACLE.
C      SOUS-PROGRAMME APPELLE PAR SIGELA.
C +++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES D'ENTREE:
C --------------------
C            COORP   : COORDONNES DU POINT
C            VECT    : VECTEUR UNITAIRE
C            IREF    : REFERENCE DU POINT
C PARAMETRES DE SORTIE:
C ---------------------
C            D       : 'DISTANCE' DU POINT A LA SURFACE
C                       (CURVE) DEFINIE PAR FFRON3(IREF,X,Y,Z)=0
C         ITEST      : = 0 DANS LA DIRECTION DU VECTEUR VECT
C                          ON N'A PAS TROUVEE LA SURFACE
C                      = 1 SINON
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : J.M. VIANO REY
C ...........................................................
      DOUBLE PRECISION VECT(*),D
      DIMENSION COORP(*),X(3),XM(3),XC(3)
C
      ITEST = 1
      S0 = FFRON3(IREF,COORP(1),COORP(2),COORP(3))
      IF ( ABS(S0) .LT. 1.E-06) THEN
         D = 0.D+00
         RETURN
      END IF
      MAX = 10000
C
      I = 1
    1 DO 2 J = 1,3
         X(J) = I*VECT(J) + COORP(J)
         XM(J) = COORP(J) - I*VECT(J)
    2 CONTINUE
      SI  = FFRON3(IREF,X(1),X(2),X(3))
      SMI = FFRON3(IREF,XM(1),XM(2),XM(3))
      IF ( ABS(SI) .LT. 1.E-06) THEN
         D = I
         RETURN
      ELSE IF ( ABS(SMI) .LT. 1.E-06) THEN
         D = -I
         RETURN
      ELSE IF ( (S0*SI) .LT. 0 ) THEN
         A = 0.
         B = I
         GOTO 3
      ELSE IF ( (S0*SMI) .LT. 0 ) THEN
         A = -I
         B = 0.
         GOTO 3
      ELSE
         I = I + 1
         IF ( I .GT. MAX ) THEN
            ITEST = 0
            D = 10.*MAX
            RETURN
         END IF
         GOTO 1
      END IF
    3 CONTINUE
      C = (A + B)/2.
      DO 4 J = 1,3
         X(J) = COORP(J) + A*VECT(J)
         XM(J) = COORP(J) + B*VECT(J)
         XC(J) = COORP(J) + C*VECT(J)
    4 CONTINUE
      VA = FFRON3(IREF,X(1),X(2),X(3))
      VB = FFRON3(IREF,XM(1),XM(2),XM(3))
      VC = FFRON3(IREF,XC(1),XC(2),XC(3))
C
      IF ( ABS(VC) .LT. 1.E-06 ) THEN
         D = C
         RETURN
      ELSE IF ( (VA*VC) .LT. 0. ) THEN
         B = C
         GOTO 3
      ELSE IF ( (VB*VC) .LT. 0. ) THEN
         A = C
         GOTO 3
      END IF
      END
