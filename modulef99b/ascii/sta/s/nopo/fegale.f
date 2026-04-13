      SUBROUTINE FEGALE(NTFR,TABFAG,NF,PT,EGAL)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : LA FACE NTFR(1:4) = LA FACE PT DE TABFAG ?  OUI => EGAL=1
C     ---   ( SP DE COLIB2 )
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. G INRIA
C     .................................................................
      INTEGER NTFR(4),TABFAG(NF,*),PT,EGAL
      INTEGER ISOM(4),IORD(4)
C
      EGAL = 0
      DO 1 J=1,4
         ISOM(J) = TABFAG(PT,3+J)
    1 CONTINUE
      CALL TRI4(NTFR,IORD)
C
      IF ( ISOM(1) .EQ. IORD(1) ) THEN
         IF ( ISOM(2) .EQ. IORD(2) ) THEN
            IF ( ISOM(3) .EQ. IORD(3) ) THEN
               IF ( ISOM(4) .EQ. IORD(4) ) THEN
                  EGAL = 1
               END IF
            END IF
         END IF
      END IF
      END
