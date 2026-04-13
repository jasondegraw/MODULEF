      SUBROUTINE PROLIG(M,X,Y,X1,Y1,X2,Y2,X3,Y3,I,IC,IE,FONINT,FFRONT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : PROJECTION D'UN POINT SUR UNE COURBE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  X1,Y1,X2,Y2  :  EXTREMITES DE LA CORDE
C  X3,Y3        :  LE POINT A PROJETER
C  I,IC,IE      :  REFERENCE DE LA FRONTIERE COURBE, NUMERO DU POINT,
C                  NUMERO DE LA LIGNE
C  OUT :
C  ---
C  X,Y          : LE POINT RESULTAT
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : MODULEF  ( REVU EN 1985 )
C  ...................................................................
      INTEGER M(*)
      LOGICAL FONINT
      EXTERNAL FFRONT
  100 FORMAT(' %% WARNING PROLIG : LA PROJECTION SUR LA FRONTIERE',I4,
     +       ' DU POINT',I4,' DE LA LIGNE',I4,' EST AMBIGUE '/
     +       '    LA DISTANCE  POINT - FRONTIERE EST TROP GRANDE '/
     +       '    ** ESSAI AVEC PROJEC : VERIFIER LE RESULTAT'/
     +       '    ET REVOIR LES DONNEES LE CAS ECHEANT')
      IMPRIM = IINFO('I')
      X21  = X2 - X1
      Y21  = Y2 - Y1
      A2A1 = X21*X21 + Y21*Y21
      X0   = X3 + Y21/2.
      Y0   = Y3 - X21/2.
C     CHOISIR PARMI LES DEUX POINTS DISTANTS D UNE DEMI CORDE
C     CELUI QUI EST T.Q X1,X0,X2 SOIT PARCOURU EN SENS DIRECT
      DELTA = Y21*(X0-X1) - X21*(Y0-Y1)
      IF ( DELTA .LE. 0 ) THEN
         X0  = X3 - Y21/2.
         Y0  = Y3 + X21/2.
      END IF
      XX1 = X0
      YY1 = Y0
      X   = X3
      Y   = Y3
C     RECHERCHER 2 POINTS POUR LESQUELS F A DES SIGNES DIFFERENTS
C
      DO 10 NITER=2,10
C        VALEUR DE LA COURBE I EN CES POINTS
         IF (FONINT) THEN
            F0 = FFRON1(M,I,X0 ,Y0 )
            F  = FFRON1(M,I,X,Y)
         ELSE
            F0 = FFRONT(I,X0 ,Y0 )
            F  = FFRONT(I,X,Y)
         END IF
C
C        RECHERCHE DU POINT DONT LE SIGNE DE LA COURBE EST DIFFERENT DE
C        CELUI DE (X3,Y3)
         IF ( F .EQ. 0 ) RETURN
         IF ( F*F0 .EQ. 0 ) THEN
            X = X0
            Y = Y0
            RETURN
         ELSE IF ( F*F0 .GT. 0 ) THEN
            X = X0
            Y = Y0
            X0 = NITER*XX1 + (1-NITER)*X3
            Y0 = NITER*YY1 + (1-NITER)*Y3
         ELSE IF ( F*F0 .LT. 0 ) THEN
C           --- X3,Y3 ET X0,Y0 SONT DE CHAQUE COTE DE LA COURBE ---
            CALL SECANT(M,XX,YY,X,Y,F,X0,Y0,F0,A2A1,I,IC,-IE,
     +         FONINT,FFRONT)
            X = XX
            Y = YY
            RETURN
         END IF
   10 CONTINUE
C     ---  NON CONVERGENCE  ---
      WRITE (IMPRIM,100) I,IC,IE
C     ---  ESSAI DE PROLIG  ---
      CALL PROJEC(M,X,Y,X1,Y1,X2,Y2,X3,Y3,I,IC,-IE,FONINT,FFRONT)
      END
