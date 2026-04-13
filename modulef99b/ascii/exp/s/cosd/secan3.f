       SUBROUTINE SECAN3(XX,YY,ZZ,X1,Y1,Z1,F1,X0,Y0,Z0,F0,DIST,I,IC,IE)
C ------------------------ UTILITAIRE SECAN3----------------------------
C
C **********************************************************************
C  METHODE DE LA SECANTE
C  RECHERCHE DE X,Y TQ FFRONT(I,X,Y)=0 POUR X,Y SUR LE SEGMENT X0,Y0, X1
C **********************************************************************
C
      DIMENSION FRCO(8)
   12 FORMAT(121('%')/' ERREUR SECAN3 : LA PROJECTION SUR LA ',I5,
     +      '-EME SURFACE ,  COTE',I2,' DE L''ELEMENT',I6,
     +      ' NECESSITE PLUS DE',I6,' ITERATIONS'
     +     /' REVOYEZ VOS DONNEES'/121('%'))
   13 FORMAT(121('%')/' ERREUR SECAN3 : LA PROJECTION SUR LE ',I5,
     +      '-EME SOUS DOMAINE DU POINT DE L''ELEMENT',I6,
     +      ' NECESSITE PLUS DE',I6,' ITERATIONS'
     +     /' REVOYEZ VOS DONNEES'/121('%'))
      IMPRIM = IINFO('I')
C      ITER = 0    OPTIM
      ITEB = 25+1.45*ALOG(DIST)
      IF ( ABS(F0).LT.1.E-05) THEN
         XX = X0
         YY = Y0
         ZZ = Z0
         RETURN
      END IF
      IF ( ABS(F1).LT.1.E-05) THEN
         XX = X1
         YY = Y1
         ZZ = Z1
         RETURN
      END IF
      X = X1
      Y = Y1
      Z = Z1
      F = F1
      FF1  =  RINFO('GRAND')
C
      DO 10 ITER = 1,ITEB
         XX = (X+X0)/2.
         YY = (Y+Y0)/2.
         ZZ = (Z+Z0)/2.
         CALL CALFC(I,XX,YY,ZZ,FRCO)
         FF = FRCO(1)
         IF ( ABS(FF).LT.1.E-05) RETURN
         IF (ABS(FF1 -FF) .LE. 1.E-06 .AND. ABS(FF) .LT. 1E-03) RETURN
         FF1  =  FF
         IF (FF*F0 .LT. 0) THEN
            X = XX
            Y = YY
            Z = ZZ
            F = FF
         ELSE IF(FF*F .LT. 0) THEN
           X0 = XX
           Y0 = YY
           Z0 = ZZ
           F0 = FF
         ELSE
           IF (IC.LE.0) THEN
               WRITE (IMPRIM,13) I,IC,ITER
               STOP
           ELSE
               WRITE (IMPRIM,12) I,IC,IE,ITER
               STOP
           END IF
          END IF
   10 CONTINUE
      IF (IC.LE.0) THEN
         WRITE (IMPRIM,13) I,IC,ITER
         STOP
      ELSE
         WRITE (IMPRIM,12) I,IC,IE,ITER
         STOP
      END IF
      END
