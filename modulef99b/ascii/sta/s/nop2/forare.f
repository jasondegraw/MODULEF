      SUBROUTINE FORARE(VOIS,SIMP,PT,CENTRE,RAYON,NE,NP,NEWNUM,
     +                  IA1,IA2,IER)
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : FORCER L'ARETE IA1,IA2
C     ---
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : P.L. GEORGE 1991
C     ................................................................
      INTEGER VOIS(3,*),SIMP(3,*),NEWNUM(*)
      REAL CENTRE(2,*),RAYON(*),PT(2,*)
      INTEGER IAS(2),DEPART(2)
C
      IAS(1) = IA1
      IAS(2) = IA2
      DEPART(1) = 0
      DEPART(2) = 0
      INDIC  = 1
      ICOUNT = 0
    1 CONTINUE
C     -------------------------------------------------------------
C     --- TROUVER UN ELEMENT CONTENANT IAS(INDIC) COMME SOMMET  ---
C     -------------------------------------------------------------
      CALL BOULE(NE,DEPART(INDIC),IAS(INDIC),VOIS,SIMP,JER)
C     ---------------------------------------------------------
C     --- TROUVER LES 2 PREMIERS ELEMENTS DU TUYAU IA1,IA2  ---
C     ---------------------------------------------------------
      CALL TUYAU(NE,IA1,IA2,DEPART(INDIC),VOIS,SIMP,PT,IEL1,IEL2,JER)
      IF ( JER .EQ. 1 ) THEN 
         IER = 0
         print *,' forare : tuyau  ia1 ia2 ier ',jer,ia1,ia2,ier
         RETURN
      ELSE IF ( JER .EQ. - 1 ) THEN
         IER = 1
         print *,' forare : tuyau ia1 ia2 ier ',jer,ia1,ia2,ier
         RETURN
      END IF
C     --------------
C     ---  SWAP  ---
C     --------------
      EPS = 1.
      CALL SWAPAR(IEL1,IEL2,SIMP,VOIS,PT,IA1,IA2,EPS,JER)
      print *,' forare : apres swapar ia1 ia2 ',ia1,ia2,jer
      IF ( JER .GE. 0 ) THEN
         ICOUNT = 0
C        ---   MISE A JOUR RAYON,CENTRE ET DEPART  ---
         CALL BOUL2(PT,SIMP(1,IEL1),CENTRE(1,IEL1),RAYON(IEL1))
         CALL BOUL2(PT,SIMP(1,IEL2),CENTRE(1,IEL2),RAYON(IEL2))
         DEPART(INDIC) = IEL1
         IF ( JER .EQ. 0 ) THEN
            IER = 0
            print *,' forare : jer ia1 ia2 ier ',jer,ia1,ia2,ier
            RETURN
         END IF
      ELSE
         ICOUNT = ICOUNT + 1
         IF ( ICOUNT .GE. 2 ) THEN
            IF ( ICOUNT .EQ. 10 ) THEN
               IER = 1
            print *,' forare : icount ia1 ia2 ier ',icount,ia1,ia2,ier
               RETURN
            END IF
            CALL SWASUI(VOIS,SIMP,PT,CENTRE,RAYON,NE,NP,NEWNUM,
     +               IEL1,IEL2,IAS(INDIC),IAS,EPS,JER)
            IF ( JER .NE. 1 ) THEN
               ICOUNT = 0
            END IF
         END IF
      END IF
C     ----------------------
C     --- TEST DE FIN    ---
C     ----------------------
      INDIC = INDIC + 1
      IF ( INDIC .EQ. 3 ) INDIC = 1
      GO TO 1
      END
