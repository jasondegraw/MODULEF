C/MEMBR ADD NAME=TRIHE3,SSI=0
      SUBROUTINE TRIHE3(PT,NSIMP,CORINI,COOR,NE,NP,NPDATA)
C   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : REMISE A L'ECHELLE
C   ---
C   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION COEF(2,2)
      INTEGER   NSIMP(3,*)
      DIMENSION PT(2,*),CORINI(2,*),COOR(2,*)
      COMMON/BOITEV/XMIN,XMAX,YMIN,YMAX,COEF
 1100 FORMAT(/' ------  MAILLAGE FINAL                   ------ '/
     +       ' NOMBRE DE POINTS                        (NP) : ',I6/
     +       ' NOMBRE DE TRIANGLES                     (NE) : ',I6)
 5100 FORMAT(/' ------  FINAL MESH                       ------ '/
     +       ' NUMBER OF POINTS                        (NP) : ',I6/
     +       ' NUMBER OF TRIANGLES                     (NE) : ',I6)
C     -----------------------------------------------------------
C     ------              REMISE                           ------
C     -----------------------------------------------------------
      IMPRIM = IINFO('IMPRIMANTE')
      IMPRE  = IINFO('BAVARD')
      ILANG = IINFO('LANGUE')
C
      DO 1 I=1,NE
         DO 1 J=1,3
            NSIMP(J,I) = NSIMP(J,I) - 4
    1 CONTINUE
      DO 2 I=1,NPDATA
         DO 2 J=1,2
            COOR(J,I) = CORINI(J,I)
    2 CONTINUE
      NP = NP - 4 - 8
      IF ( NP .GT. NPDATA ) THEN
         DO 3 I=NPDATA+1,NP
            DO 3 J=1,2
               COOR(J,I)  = ( PT(J,I+12) - COEF(2,J) ) / COEF(1,J)
    3    CONTINUE
         DO 4 I=1,NE
            DO 4 J=1,3
               IS = NSIMP(J,I)
               IF ( IS .GT. NPDATA+8 ) THEN
                  NSIMP(J,I) = IS - 8
               END IF
    4    CONTINUE
      END IF
      IF ( IMPRE .GE. 2 ) THEN
         IF ( ILANG .EQ. 0 ) THEN
            WRITE (IMPRIM,1100)  NP,NE
         ELSE IF ( ILANG .EQ. 1 ) THEN
            WRITE (IMPRIM,5100)  NP,NE
         END IF
      END IF
      END
