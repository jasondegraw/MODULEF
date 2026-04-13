      SUBROUTINE CHREVO (NBNDCH,COOR,NDGAMA,COOL,COOEXT,NBORD,
     .                   LOXN,DF,SM)
C
C***********************************************************************
C     BUT : CALCUL DES FORCES NODALES IMPOSEES A PARTIR DE LA DONNEE
C           DES DENSITES DE FORCE PAR PORTIONS DE FRONTIERE POUR DES
C           PROBLEMES A SYMETRIE DE REVOLUTION.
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
C                             L'EST PAR UNE DENSITE EXPRIMEE EN (X,Y),
C              LOXN(I)=.FALSE. : LA I-IEME PORTION DE FRONTIERE CHARGEE
C                             L'EST PAR UNE DENSITE EXPRIMEE EN (N,T),
C     DF     : TABLEAU REEL DES DENSITES DE FORCE PAR PORTION DE
C              FRONTIERE.
C     ARGUMENT DE SORTIE :
C     --------------------
C     SM     : TABLEAU DOUBLE PRECISION DES SECONDS MEMBRES IMPOSES.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JANVIER 1990                 :
C-----------------------------------------------------------------------
C
      LOGICAL          LOXN,TOURNE
      INTEGER          NBORD(2),NDGAMA(NBNDCH)
      REAL             DF(2)
      DOUBLE PRECISION ALPHA,ANG0,COOEXT(4),COOL(2,NBNDCH),COOR(2,NOE),
     .                 FID,FIG,F1D,F1G,F2D,F2G,H1,H2,PI,PIPHI1,PIPHI2,
     .                 RI,SCOOC,SCOOR,SM(NTDL),THEATA,THETA1,THETA2,X,Y
      COMMON /CTFPAR/  NTDL,NOE,CTFPA1(13)
C
C - - CAS PARTICULIER D'UN SEUL NOEUD CHARGE
C
      IF (NBNDCH.EQ.1)  THEN
         CALL CHARA1 (NDGAMA,COOL,COOEXT,NBORD,LOXN,DF,SM)
         RETURN
      END IF
C
C - - DESCRIPTION PAR ZONES DES PORTIONS DE FRONTIERES CHARGEES
C
      TOURNE = .NOT.LOXN
      PI     = DACOS (-1.D0)
      PIPHI1 = PI*DBLE (DF(1))
      PIPHI2 = PI*DBLE (DF(2))
C
C - - SI LES DENSITES DE FORCES SONT DONNEES EN REPERE (N,T),
C - - PREPARATION DES ROTATIONS DE REPERES
C
      IF (TOURNE)  THEN
         SCOOR = COOL(1,NBNDCH)+COOL(2,NBNDCH)
         ANG0  = 0.D0
         DO 1 I=1,NOE
         SCOOC = COOR(1,I)+COOR(2,I)
         IF (SCOOC.GT.SCOOR)  THEN
            ANG0 = PI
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
         RI     = COOEXT(1)
         X      = DABS (COOL(1,1)-   RI    )
         Y      = DABS (COOL(2,1)-COOEXT(2))
         H1     = DSQRT (X*X+Y*Y)
         THETA1 = THEATA (X,Y)
         FIG    = H1*(RI-DSIN (THETA1)/3.D0)
         F1G    = PIPHI1*FIG
         F2G    = PIPHI2*FIG
      ELSE
         F1G    = 0.D0
         F2G    = 0.D0
      END IF
      RI     = COOL(1,1)
      X      = DABS (COOL(1,2)-    RI   )
      Y      = DABS (COOL(2,2)-COOL(2,1))
      H2     = DSQRT (X*X+Y*Y)
      THETA2 = THEATA (X,Y)
      FID    = H2*(RI+H2*DSIN (THETA2)/3.D0)
      F1D    = PIPHI1*FID
      F2D    = PIPHI2*FID
      IF (TOURNE)  THEN
         IF (NBORD(1).EQ.0)  THEN
            ALPHA = ANG0+THETA1
            CALL ROTAFF (ALPHA,F1G,F2G)
         END IF
         ALPHA = ANG0+THETA2
         CALL ROTAFF (ALPHA,F1D,F2D)
      END IF
      SM(IEQ1) = SM(IEQ1)+F1G+F1D
      SM(IEQ2) = SM(IEQ2)+F2G+F2D
C
C - - NOEUD COURANT
C
      IF (NBNDCH.GT.2)  THEN
         DO 3 I=2,NBNDCH-1
         IEQ2   = 2*NDGAMA(I)
         IEQ1   = IEQ2-1
         THETA1 = THETA2
         H1     = H2
         RI     = COOL(1,I)
         X      = DABS (COOL(1,I+1)-    RI   )
         Y      = DABS (COOL(2,I+1)-COOL(2,I))
         H2     = DSQRT (X*X+Y*Y)
         THETA2 = THEATA (X,Y)
         FIG    = H1*(RI-H1*DSIN (THETA1)/3.D0)
         F1G    = PIPHI1*FIG
         F2G    = PIPHI2*FIG
         FID    = H2*(RI+H2*DSIN (THETA2)/3.D0)
         F1D    = PIPHI1*FID
         F2D    = PIPHI2*FID
         IF (TOURNE)  THEN
            ALPHA = ANG0+THETA1
            CALL ROTAFF (ALPHA,F1G,F2G)
            ALPHA = ANG0+THETA2
            CALL ROTAFF (ALPHA,F1D,F2D)
         END IF
         SM(IEQ1) = SM(IEQ1)+F1G+F1D
         SM(IEQ2) = SM(IEQ2)+F2G+F2D
    3    CONTINUE
      END IF
C
C - - DERNIER NOEUD DE LA PORTION TRAITEE
C
      IEQ2   = 2*NDGAMA(NBNDCH)
      IEQ1   = IEQ2-1
      H1     =H2
      THETA1 = THETA2
      FIG    = H1*(RI-H1*DSIN (THETA1)/3.D0)
      F1G    = PIPHI1*FIG
      F2G    = PIPHI2*FIG
      IF (NBORD(2).EQ.0)  THEN
         RI     = COOL(1,NBNDCH)
         X      = DABS (      RI      -COOEXT(3))
         Y      = DABS (COOL(2,NBNDCH)-COOEXT(4))
         H2     = DSQRT (X*X+Y*Y)
         THETA2 = THEATA (X,Y)
         FID    = H2*(RI+DSIN (THETA2)/3.D0)
         F1D    = PIPHI1*FID
         F2D    = PIPHI2*FID
      ELSE
         F1D    = 0.D0
         F2D    = 0.D0
      END IF
      IF (TOURNE)  THEN
         ALPHA = ANG0+THETA1
         CALL ROTAFF (ALPHA,F1G,F2G)
         IF (NBORD(2).EQ.0)  THEN
            ALPHA = ANG0+THETA2
            CALL ROTAFF (ALPHA,F1D,F2D)
         END IF
      END IF
      SM(IEQ1) = SM(IEQ1)+F1G+F1D
      SM(IEQ2) = SM(IEQ2)+F2G+F2D
C
      END
