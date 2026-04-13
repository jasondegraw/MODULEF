      SUBROUTINE CHELPL (NBNDCH,COOR,NDGAMA,COOL,COOEXT,NBORD,LOXN,DF,
     .                   SM)
C
C-----------------------------------------------------------------------
C     BUT : CALCUL DES FORCES NODALES IMPOSEES A PARTIR DE LA DONNEE
C           DES DENSITES DE FORCE PAR PORTIONS DE FRONTIERE POUR DES
C           PROBLEMES D'ELASTICITE PLANE.
C     ARGUMENTS D'ENTREE :
C     --------------------
C     COOR   : TABLEAU DOUBLE PRECISION DES COORDONNEES DES NOEUDS DU
C              MAILLAGE,
C     NDGAMA : TABLEAU ENTIER DES NUMEROS DES NOEUDS CHARGES,
C     COOL   : TABLEAU DOUBLE PRECISION DES COORDONNEES DES NOEUDS
C              CHARGES,
C     COOEXT : TABLEAU DOUBLE PRECISION DES COORDONNEES DES NOEUDS
C              EXTREMES EVENTUELLEMENT SUPPRIMES DE LA LISTE,
C     NBORD  : TABLEAU ENTIER DE L'ETAT DE BORD OU NON DES NOEUDS
C              EXTREMES DE LA ZONE REFERENCEE,
C     LOXN   : TABLEAU LOGIQUE TEL QUE :
C              LOXN(I)=.TRUE.  : LA I-IEME PORTION DE FRONTIERE CHARGEE
C                              L'EST PAR UNE DENSITE EXPRIMEE EN (X,Y),
C              LOXN(I)=.FALSE. : LA I-IEME PORTION DE FRONTIERE CHARGEE
C                              L'EST PAR UNE DENSITE EXPRIMEE EN (N,T),
C     DF     : TABLEAU REEL DES DENSITES DE FORCE PAR PORTION DE
C              FRONTIERE.
C     ARGUMENT DE SORTIE :
C     --------------------
C     SM     : TABLEAU DOUBLE PRECISION DES SECONDS MEMBRES IMPOSES.
C-----------------------------------------------------------------------
C     PROGRAMMEUR J.-C. LATIL CNRS-LMA, JANVIER 1990                   :
C-----------------------------------------------------------------------
C
      LOGICAL          LOXN,TOURNE
      INTEGER          NBORD(2),NDGAMA(NBNDCH)
      REAL             DF(2)
      DOUBLE PRECISION ALPHA,ANG0,COOEXT(4),COOL(2,NBNDCH),COOR(2,NOE),
     .                 FID,FIG,F1D,F1G,F2D,F2G,H1,H2,PHI1,PHI2,SCOOC,
     .                 SCOOR,SM(NTDL),THEATA,THETA1,THETA2,XD,XG,YD,YG
      COMMON /CTFPAR/  NTDL,NOE,CTFPA1(13)
C
C - - CAS PARTICULIER D'UN SEUL NOEUD CHARGE
C
      IF (NBNDCH.EQ.1)  THEN
         CALL CHARP1 (NDGAMA,COOL,COOEXT,NBORD,LOXN,DF,SM)
         RETURN
      END IF
C
C - - DESCRIPTION PAR ZONES DES PORTIONS DE FRONTIERES CHARGEES
C
      TOURNE = .NOT.LOXN
      PHI1   = DBLE (DF(1))
      PHI2   = DBLE (DF(2))
C
C - - SI LES DENSITES DE FORCES SONT DONNEES EN REPERE (N,T),
C - - PREPARATION DES ROTATIONS DE REPERES : SENS DE LA NORMALE
C
      IF (TOURNE)  THEN
         SCOOR = COOL(1,NBNDCH)+COOL(2,NBNDCH)
         ANG0  = 0.D0
         DO 1 I=1,NOE
         SCOOC = COOR(1,I)+COOR(2,I)
         IF (SCOOC.GT.SCOOR)  THEN
            ANG0 = DACOS (-1.D0)
            GO TO 2
         END IF
    1    CONTINUE
      END IF
C
C - - PREMIER NOEUD DE LA PORTION TRAITEE
C
    2 IEQ2 = 2*NDGAMA(1)
      IEQ1 = IEQ2-1
      IF (NBORD(1).EQ.0)  THEN
         XG  = DABS (COOL(1,1)-COOEXT(1))
         YG  = DABS (COOL(2,1)-COOEXT(2))
         H1  = DSQRT (XG*XG+YG*YG)
         FIG = .5D0*H1
         F1G = PHI1*FIG
         F2G = PHI2*FIG
      ELSE
         F1G = 0.D0
         F2G = 0.D0
      END IF
      XD  = DABS (COOL(1,2)-COOL(1,1))
      YD  = DABS (COOL(2,2)-COOL(2,1))
      H2  = DSQRT (XD*XD+YD*YD)
      FID = .5D0*H2
      F1D = PHI1*FID
      F2D = PHI2*FID
      IF (TOURNE)  THEN
         IF (NBORD(1).EQ.0)  THEN
            THETA1 = THEATA (XG,YG)
            ALPHA  = ANG0+THETA1
            CALL ROTAFF (ALPHA,F1G,F2G)
         END IF
         THETA2 = THEATA (XD,YD)
         ALPHA  = ANG0+THETA2
         CALL ROTAFF (ALPHA,F1D,F2D)
      END IF
      SM(IEQ1) = SM(IEQ1)+F1G+F1D
      SM(IEQ2) = SM(IEQ2)+F2G+F2D
C
C - - NOEUD COURANT
C
      IF (NBNDCH.GT.2)  THEN
         DO 3 I=2,NBNDCH-1
         IEQ2 = 2*NDGAMA(I)
         IEQ1 = IEQ2-1
         H1   = H2
         XD   = DABS (COOL(1,I+1)-COOL(1,I))
         YD   = DABS (COOL(2,I+1)-COOL(2,I))
         H2   = DSQRT (XD*XD+YD*YD)
         FIG  = .5D0*H1
         F1G  = PHI1*FIG
         F2G  = PHI2*FIG
         FID  = .5D0*H2
         F1D  = PHI1*FID
         F2D  = PHI2*FID
         IF (TOURNE)  THEN
            THETA1 = THETA2
            ALPHA  = ANG0+THETA1
            CALL ROTAFF (ALPHA,F1G,F2G)
            THETA2 = THEATA (XD,YD)
            ALPHA  = ANG0+THETA2
            CALL ROTAFF (ALPHA,F1D,F2D)
         END IF
         SM(IEQ1) = SM(IEQ1)+F1G+F1D
         SM(IEQ2) = SM(IEQ2)+F2G+F2D
    3    CONTINUE
      END IF
C
C - - DERNIER NOEUD DE LA PORTION TRAITEE
C
      IEQ2 = 2*NDGAMA(NBNDCH)
      IEQ1 = IEQ2-1
      H1   = H2
      FIG  = .5D0*H1
      F1G  = PHI1*FIG
      F2G  = PHI2*FIG
      IF (NBORD(2).EQ.0)  THEN
         XD  = DABS (COOL(1,NBNDCH)-COOEXT(3))
         YD  = DABS (COOL(2,NBNDCH)-COOEXT(4))
         H2  = DSQRT (XD*XD+YD*YD)
         FID = .5D0*H2
         F1D = PHI1*FID
         F2D = PHI2*FID
      ELSE
         F1D = 0.D0
         F2D = 0.D0
      END IF
      IF (TOURNE)  THEN
         THETA1 = THETA2
         ALPHA  = ANG0+THETA1
         CALL ROTAFF (ALPHA,F1G,F2G)
         IF (NBORD(2).EQ.0)  THEN
            THETA2 = THEATA (XD,YD)
            ALPHA  = ANG0+THETA2
            CALL ROTAFF (ALPHA,F1D,F2D)
         END IF
      END IF
      SM(IEQ1) = SM(IEQ1)+F1G+F1D
      SM(IEQ2) = SM(IEQ2)+F2G+F2D
C
      END
