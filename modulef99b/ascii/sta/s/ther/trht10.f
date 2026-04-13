      SUBROUTINE TRHT10(NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,X,Y,SUR,LSUR,ARET,LARET,NOREF,AE)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : CALCUL DE LA MATRICE ELEMENTAIRE DE RAIDEUR
C     ---   POUR UN PROBLEME THERMIQUE
C           METHODE P1 NON CONFORME
C     PARAMETRES D'ENTREE : VOIR TR2P1D
C     -------------------
C     PARAMETRE RESULTAT :
C     ------------------
C     AE : TABLEAU DE SORTIE OU EST STOSUREE LA PARTIE
C          TRIANGULAIRE INFERIEURE DE LA MATRICE ELEMENTAIRE
C          DE RAIDEUR DE HAUT EN BAS ET DE GAUCHE A DROITE
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : F. HERMELINE LAN189
C     .............................................................
      DIMENSION AE(*),NOTELM(*),ARET(*),SUR(*),X(*),Y(*),NOREF(*)
      COMMON/THELA0/IV,IS,IL,IP,X21,Y21,X31,Y31,X32,Y32,DELTA,
     +              D1,D2,D3,NW(1010)
C
      NSTOC =  1
      NMMAST = 6
      IF ( NOCAL .LE. 1 ) THEN
         NTYTA = 2
         NINDI = 1
         LSUR  = 3
         LARET = 1
         RETURN
      END IF
C
C     -- CALCUL DU JACOBIEN DELTA ET DES LONGUEURS DES
C     COTES D1,D2,D3 DU TRIANGLE
C
      IF ( IS .LE. 0 ) THEN
         X21 = X(2)-X(1)
         Y21 = Y(2)-Y(1)
         X31 = X(3)-X(1)
         Y31 = Y(3)-Y(1)
         X32 = X(3)-X(2)
         Y32 = Y(3)-Y(2)
         DELTA = X21*Y31-X31*Y21
         D1 = SQRT(X21*X21+Y21*Y21)
         D2 = SQRT(X32*X32+Y32*Y32)
         D3 = SQRT(X31*X31+Y31*Y31)
         IS = 1
      END IF
C
C     -- CALCUL DE LA MATRICE ELEMENTAIRE DE RAIDEUR
C
C     -- CONTRIBUTION DES INTEGRALES DE SURFACE
C
      IF ( ABS(NOTELM(1)) .GE. 20 ) THEN
         XG     = ( X(1) + X(2) + X(3) ) / 3.
         YG     = ( Y(1) + Y(2) + Y(3) ) / 3.
         LONG   = 1
C NON TRAITE !!!!!!!!!!!!!!!!!!         IF ( NOTELM(1) .LT. 0 ) LONG = 3
         N      = 0
         CALL SPUTTH('COND',NDSDE,XG,YG,N,LONG,SUR(1))
      END IF
      A = (X31*X31+Y31*Y31)*SUR(1)/DELTA
      B = (-X31*X21-Y31*Y21)*SUR(1)/DELTA
      C = (X21*X21+Y21*Y21)*SUR(1)/DELTA
      AE(1) = 2.*C
      AE(2) = -2.*(B+C)
      AE(3) = 2.*(A+2.*B+C)
      AE(4) = 2.*B
      AE(5) = -2.*(A+B)
      AE(6) = 2.*A
C
C     -- CONTRIBUTION DES INTEGRALES DE BORD
C
      IF ( NOREF(1) .GT. 0 ) THEN
         IF ( ABS(NOTELM(2)) .GE. 20 ) THEN
            XG     = ( X(1) + X(2) ) / 2.
            YG     = ( Y(1) + Y(2) ) / 2.
            LONG   = 1
            N      = 0
            CALL SPUTTH('ECHA',NOREF(1),XG,YG,N,LONG,ARET(1))
         END IF
         A = D1*ARET(1)
         AE(1)=AE(1)+A
         AE(3)=AE(3)+A/3.
         AE(5)=AE(5)-A/3.
         AE(6)=AE(6)+A/3.
      END IF
C
      IF ( NOREF(2) .GT. 0 ) THEN
         IF ( ABS(NOTELM(3)) .GE. 20 ) THEN
            XG     = ( X(3) + X(2) ) / 2.
            YG     = ( Y(3) + Y(2) ) / 2.
            LONG   = 1
            N      = 0
            CALL SPUTTH('ECHA',NOREF(2),XG,YG,N,LONG,ARET(2))
         END IF
         B = D2*ARET(2)
         AE(1)=AE(1)+B/3.
         AE(3)=AE(3)+B
         AE(4)=AE(4)-B/3.
         AE(6)=AE(6)+B/3.
      END IF
C
      IF ( NOREF(3) .GT. 0 ) THEN
         IF ( ABS(NOTELM(4)) .GE. 20 ) THEN
            XG     = ( X(3) + X(1) ) / 2.
            YG     = ( Y(3) + Y(1) ) / 2.
            LONG   = 1
            N      = 0
            CALL SPUTTH('ECHA',NOREF(3),XG,YG,N,LONG,ARET(3))
         END IF
         C = D3*ARET(3)
         AE(1)=AE(1)+C/3.
         AE(2)=AE(2)-C/3.
         AE(3)=AE(3)+C/3.
         AE(6)=AE(6)+C
      END IF
      END
