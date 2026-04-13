      SUBROUTINE TSTFFV ( IPF,GEO4,NAFF,FACFRO,FACVIS,FACSUS )
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TESTER SI UNE FACE EST FRONTIERE ET SI ELLE EST VISIBLE
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  ENTREE :
C  ------
C      IPF  : POINTEUR DANS GEO4 DE LA FACE A TESTER
C      GEO4 : TABLEAU GEO4 EXTRAIT DE LA SD GEOM
C      NAFF : TABLEAU DES ARETES VISIBLES ,INITIALISE DANS DEFARV.
C  SORTIE :
C  ------
C      FACFRO :   .TRUE.  SI LA FACE EST FRONTIERE
C      FACVIS :   .TRUE.  SI LA FACE EST VISIBLE
C      FACSUS :   .TRUE.  SI LA FACE EST SUSPECTE C'EST A DIRE
C                 SI UNE PARTIE RISQUE D'ETRE VISIBLE ET PAS L'AUTRE
C                 CETTE SITUATION N'ARRIVE QUE POUR DES ELEMENTS COURBES
C                 LA FACE SERA QUAND MEME CONSIDEREE COMME VISIBLE
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : ARDESHIR GOLGOLAB   INRIA-JUILLET 1987
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
      INTEGER GEO4(*),NAFF(*)
      LOGICAL FACFRO,FACVIS,FACSUS,PLAT
C
      NBVIS = 0
      ISTEP = 1
      PLAT = .TRUE.
      NBRAR  = GEO4(IPF+1)
      IF ( NBRAR.EQ.6 .OR. NBRAR.EQ.8 ) THEN
         PLAT = .FALSE.
         ISTEP = 2
      ENDIF
      IF ( NBRAR .LE. 0 ) GO TO 100
      DO 10 J= IPF+2 , IPF+1+NBRAR , ISTEP
         NUAGLO = ABS( GEO4(J) )
         IF ( NAFF(NUAGLO) .EQ. 0 .AND. PLAT ) GOTO 50
         IF ( .NOT. PLAT ) THEN
            NUAGLS = ABS( GEO4(J+1) )
            IF ( NAFF(NUAGLO).NE.0 .OR. NAFF(NUAGLS).NE.0 ) THEN
               NBVIS = NBVIS+1
            ENDIF
         ENDIF
   10 CONTINUE
      IF ( .NOT. PLAT ) THEN
         IF ( NBVIS .LE. 1 ) GOTO 50
         IF ( NBVIS .LT. NBRAR/2 ) GOTO 150
      ENDIF
C ----- LA FACE EST VISIBLE
      FACFRO = .TRUE.
      FACVIS = .TRUE.
      FACSUS = .FALSE.
      RETURN
C ----- LA FACE EST FRONTIERE MAIS NON VISIBLE
   50 FACFRO = .TRUE.
      FACVIS = .FALSE.
      FACSUS = .FALSE.
      RETURN
C ----- LA FACE EST INTERNE
  100 FACFRO = .FALSE.
      FACVIS = .FALSE.
      FACSUS = .FALSE.
      RETURN
C ----- LA FACE EST SUSPECTE
  150 FACFRO = .TRUE.
      FACVIS = .TRUE.
      FACSUS = .TRUE.
      END
