      SUBROUTINE TSHT10(NOCAL,NOTELF,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,
     +                  X,Y,SUR,LSUR,ARET,LARET,NOREF,NDSM,BE)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : CALCUL DU SECOND MEMBRE ELEMENTAIRE POUR UN
C     ---   PROBLEME THERMIQUE
C           METHODE P1 NON CONFORME
C     PARAMETRES D'ENTREE : VOIR TS2P1D
C     -------------------
C     PARAMETRE RESULTAT :
C     ------------------
C     BE : TABLEAU DE SORTIE A DOUBLE ENTREE OU SONT STOCKES
C          LES SECONDS MEMBRES ELEMENTAIRES CORRESPONDANT A
C          CHAQUE FONCTION DONNEE
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : F HERMELINE LAN 189
C     ............................................................
      DIMENSION BE(NDSM,*),SUR(NDSM,*),ARET(NDSM,*),X(*),Y(*)
      INTEGER NOTELF(*),NOREF(*)
      COMMON/THELA0/IV,IS,IL,IP,X21,Y21,X31,Y31,X32,Y32,DELTA,
     +              D1,D2,D3,NW(1010)
C
      NMMAST = 3*NDSM
      NSTOC  = - 1
      IF ( NOCAL .LE. 1 ) THEN
         NMMAST = 3*NDSM
         NTYTA  = 2
         NSTOC  = -1
         NINDI  = 2
         LSUR = 3*NDSM
         LARET =  NDSM
         RETURN
      END IF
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
C     -- CONTRIBUTION DES INTEGRALES DE SURFACE POUR CHAQUE CAS
C
      IF ( ABS(NOTELF(2)) .GE. 20 ) THEN
         DO 10 L=1,3
            M = L
            MP1 = M + 1
            IF ( L .EQ. 3 ) MP1 = 1
            XG     = ( X(M) + X(MP1) ) / 2.
            YG     = ( Y(M) + Y(MP1) ) / 2.
            LONG   = NDSM
            N      = 0
            CALL SPUTTH('SOUR',NDSDE,XG,YG,N,LONG,SUR(1,L))
   10    CONTINUE
      END IF
C
      DO 2 II=1,NDSM
         DO 1 I=1,3
           BE(II,I) = DELTA*SUR(II,I)/6.
    1    CONTINUE
    2 CONTINUE
C
C     --  CONTRIBUTION DES INTEGRALES DE BORD POUR CHAQUE CAS
C
      IF ( NOREF(1) .GT. 0 ) THEN
         IF ( ABS(NOTELF(2)) .GE. 20 ) THEN
            XG     = ( X(1) + X(2) ) / 2.
            YG     = ( Y(1) + Y(2) ) / 2.
            LONG   = NDSM
            N      = 0
            CALL SPUTTH('FLUX',NOREF(1),XG,YG,N,LONG,ARET(1,1))
         END IF
         DO 11 II=1,NDSM
            BE(II,1) = BE(II,1) + D1*ARET(II,1)
   11    CONTINUE
      END IF
C
      IF ( NOREF(2) .GT. 0 ) THEN
         IF ( ABS(NOTELF(3)) .GE. 20 ) THEN
            XG     = ( X(3) + X(2) ) / 2.
            YG     = ( Y(3) + Y(2) ) / 2.
            LONG   = NDSM
            N      = 0
            CALL SPUTTH('FLUX',NOREF(2),XG,YG,N,LONG,ARET(1,2))
         END IF
         DO 21 II=1,NDSM
            BE(II,2) = BE(II,2) + D2*ARET(II,2)
   21    CONTINUE
      END IF
C
      IF ( NOREF(3) .GT. 0 ) THEN
         IF ( ABS(NOTELF(4)) .GE. 20 ) THEN
            XG     = ( X(3) + X(1) ) / 2.
            YG     = ( Y(3) + Y(1) ) / 2.
            LONG   = NDSM
            N      = 0
            CALL SPUTTH('FLUX',NOREF(3),XG,YG,N,LONG,ARET(1,3))
         END IF
         DO 31 II=1,NDSM
            BE(II,3) = BE(II,3) + D3*ARET(II,3)
   31    CONTINUE
      END IF
      END
