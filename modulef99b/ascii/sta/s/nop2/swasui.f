      SUBROUTINE SWASUI(VOIS,SIMP,PT,CENTRE,RAYON,NE,NP,NEWNUM,
     +                  IEL1,IEL2,IA1,IAS,EPS,IER)
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : SWAPPER PLUS LOIN  DEPUIS IAS
C     ---
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : P.L. GEORGE 1991
C     ................................................................
      INTEGER VOIS(3,*),SIMP(3,*),NEWNUM(*)
      REAL CENTRE(2,*),RAYON(*),PT(2,*)
      INTEGER IS(3),IV(3),IAS(2),PERMU(3,3)
      DATA PERMU / 1,2,3,  2,3,1,  3,1,2/
C     ---------------------------------------------------------------
C     TROUVER IELE1, IELE2, DEBUT DU TUYAU IA1... (NE SWAPPANT PAS)
C     ---------------------------------------------------------------
      IAT = IA1
      IELI1 = IEL1
      IELI2 = IEL2
      IA1 = IAS(1)
      IA2 = IAS(2)
    1 CONTINUE
C      IPOS = 0
      DO 2 I=1,3
         IF ( SIMP(I,IELI1) .EQ. IAT ) THEN
C            IPOS = I
            IELE2 = IELI2
            IELE1 = IELI1
            GO TO 4
         END IF
    2 CONTINUE
C      IPOS = 0
      DO 3 I=1,3
         IF ( SIMP(I,IELI2) .EQ. IAT ) THEN
C            IPOS = I
            IELE2 = IELI1
            IELE1 = IELI2
            GO TO 4
         END IF
    3 CONTINUE
    4 CONTINUE
C     ---------------------------
C     CHERCHER LE SUIVANT
C     ---------------------------
C      IPOS = 0
      IESSAI = 0
      DO 9 I=1,3
         IF ( VOIS(I,IELE2) .NE. IELE1 ) THEN
            IESSAI = IESSAI + 1
            IF ( IESSAI .GT. 2 ) THEN
               IER = 1
               RETURN
            END IF
            IEL3 = VOIS(I,IELE2)
            IF ( IEL3 .EQ. 0 ) THEN
               GO TO 8
            ELSE
               I3 = SIMP(1,IEL3)
               CALL TRISUR(PT(1,IA1),PT(1,IA2),PT(1,I3),VOL1)
               I3 = SIMP(2,IEL3)
               CALL TRISUR(PT(1,IA1),PT(1,IA2),PT(1,I3),VOL2)
               I3 = SIMP(3,IEL3)
               CALL TRISUR(PT(1,IA1),PT(1,IA2),PT(1,I3),VOL3)
               ISIGN = 0
               IF ( VOL1 .LT. 0 ) ISIGN =  ISIGN + 1
               IF ( VOL2 .LT. 0 ) ISIGN =  ISIGN + 1
               IF ( VOL3 .LT. 0 ) ISIGN =  ISIGN + 1
               IF ( ISIGN .EQ. 1 .OR. ISIGN .EQ. 2 ) THEN
                  DO 5 J=1,3
                     IS(J) = SIMP(PERMU(J,I),IELE2)
                     IV(J) = VOIS(PERMU(J,I),IELE2)
    5             CONTINUE
                  DO 6 J=1,3
                     SIMP(J,IELE2) = IS(J)
                     VOIS(J,IELE2) = IV(J)
    6             CONTINUE
                  IAR1 = SIMP(1,IELE2)
                  IPOS = 0
                  DO 7 J=1,3
                     IF ( VOIS(J,IEL3) .EQ. IELE2 ) THEN
                        IPOS = J
                     END IF
    7             CONTINUE
                  IAR2 = SIMP(IPOS,IEL3)
C                 ---------------------------
C                 ---  TENTATIVE DE SWAP  ---
C                 ---------------------------
                  CALL SWAPAR(IELE2,IEL3,SIMP,VOIS,PT,IAR1,IAR2,EPS,JER)
                  IF ( JER .GE. 0 ) THEN
                     IER = 0
C                    ---   MISE A JOUR RAYON,CENTRE  ---
            CALL BOUL2(PT,SIMP(1,IELE2),CENTRE(1,IELE2),RAYON(IELE2))
            CALL BOUL2(PT,SIMP(1,IEL3),CENTRE(1,IEL3),RAYON(IEL3))
                     RETURN
                  ELSE
                     IER = 1
                     IELI1 = IELE2
                     IELI2 = IEL3
                     IAT   = IAR1
                     GO TO 1
                  END IF
               ELSE
                  GO TO 8
               END IF
            END IF
         END IF
    8    CONTINUE
    9 CONTINUE
      END
