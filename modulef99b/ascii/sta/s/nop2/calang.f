      SUBROUTINE CALANG(NE,NP,COOR,SIMP,TANG,IN,NBOBTU)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DES ANGLES DE LA TRIANGULATION  (IN = TRUE EN ENTREE)
C ---
C OUT : TANG : TABLEAU DES VALEURS DES ANGLES
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : J.M. NIZARD (STAGIAIRE MODULEF) AVRIL 1990
C .....................................................................
      INTEGER SIMP(3,NE)
      REAL COOR(2,NP),TANG(3,NE)
      REAL PI,PISUR2,DEPIS3
      LOGICAL IN
C
 1100 FORMAT(' L''ANGLE ',I6,' DU TRIANGLE ',I6,' VAUT ',I6,' DEGRES')  #F
 1200 FORMAT(/' IL Y A ',I6,' ANGLE(S) OBTUS DANS CE MAILLAGE'/)        #F
 1300 FORMAT(' REPARTI(S) EN ',I6,' ANGLES(S) ENTRE  90 ET 120 DEGRES') #F
 1400 FORMAT('               ',I6,' ANGLES(S) PLUS GRAND')              #F
 1500 FORMAT(/' IL RESTE ',I6,' ANGLES OBTUS DANS LE MAILLAGE'/)        #F
C1100 FORMAT(' ANGLE ',I6,' OF TRIANGLE ',I6,' MEASURES ',I6,' DEGRES') #GB
C1200 FORMAT(/' THERE ARE ',I6,' OBTUSE ANGLE(S) IN THIS MESH'/)        #GB
C1300 FORMAT(' DISTRIBUTED AS ',I6,' ANGLES BETWEEN 90 AND 120 DEGRES') #GB
C1400 FORMAT('                ',I6,' LARGER ANGLES')                    #GB
C1500 FORMAT(/' IT REMAINS ',I6,' OBTUSE ANGLES IN THE MESH'/)          #GB
C
      IMPRIM = IINFO('I')
      IMPRE  = IINFO('BAVARD')
C
      PI     = 3.141593
      PISUR2 = PI/2.
      DEPIS3 = 2*PI/3.
C
      NBOBTU  = 0
      NOBE1   = 0
      NOBE2   = 0
C     ----------------------------
C      CALCUL DES ANGLES  ET BILAN
C     ----------------------------
      DO 2 I = 1,NE
         IF ( SIMP(1,I) .LE. 0 ) GO TO 2
         CALL KALANG(COOR,SIMP(1,I),TANG(1,I))
         DO 1 J=1,3
            ANG = TANG(J,I)
            IF ( ANG.GE.PISUR2 .AND. ANG.LT.DEPIS3 ) THEN
               NOBE1  = NOBE1  + 1
               NBOBTU = NBOBTU + 1
            ELSE IF ( ANG.GE.DEPIS3 ) THEN
               NOBE2  = NOBE2  + 1
               NBOBTU = NBOBTU + 1
            END IF
            IF ( IMPRE .GT. 6  .AND.  ANG .GT. PISUR2 ) THEN
                XANG  = ANG*(180./PI)
                NTANG = INT(XANG)
                WRITE(IMPRIM,1100) J,I,NTANG
            END IF
    1    CONTINUE
    2 CONTINUE
C
      IF ( IMPRE .GE. 1 ) THEN
         IF ( IN ) THEN
            WRITE(IMPRIM,1200) NBOBTU
         ELSE
            WRITE(IMPRIM,1500) NBOBTU
         END IF
         IF ( IMPRE .GT. 3 ) THEN
            WRITE(IMPRIM,1300) NOBE1
            WRITE(IMPRIM,1400) NOBE2
         END IF
      END IF
      END
