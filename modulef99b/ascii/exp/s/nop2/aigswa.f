      SUBROUTINE AIGSWA(NE,NP,IEL1,IEL2,SIMP,ELEM,VOIS,COOR,ANGL,
     +                   EPS,IFRO,IRET,NEMAX)
C   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : SWAPPER LA DIAGONALE ENTRE LES 2 TRIANGLES  IEL1 ET IEL2
C   ---   POUR AMELIORER LES ANGLES.
C   INPUT  : NE,NP,SIMP,ELEM,VOIS,COOR,ANGL
C   OUTPUT : IRET : 1 SI OK, 0 SINON (ON N'A RIEN FAIT DANS CE CAS)
C            ELEM,SIMP,VOIS,ANGL
C   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : P.L. GEORGE INRIA 1990
C   .................................................................
      INTEGER  ELEM(7,NEMAX),SIMP(3,NEMAX),VOIS(3,NEMAX),IFRO(*)
      REAL COOR(2,NP),ANGL(3,NEMAX)
C
      INTEGER IS(6,2)
      INTEGER  PERMU(3,3)
      DATA PERMU/ 1,2,3,  2,3,1,  3,1,2/
C
      IRET = 0
      NDSDE1 = ELEM(1,IEL1)
      NDSDE2 = ELEM(1,IEL2)
      IF ( NDSDE1 .NE. NDSDE2 ) THEN
         RETURN
      END IF
C
      IPOS1 = 0
      DO 1 I=1,3
         IF ( VOIS(I,IEL1) .EQ. IEL2 ) IPOS1 = I
    1 CONTINUE
      IA1 = SIMP(IPOS1,IEL1)
      IPOS2 = 0
      DO 2 I=1,3
         IF ( VOIS(I,IEL2) .EQ. IEL1 ) IPOS2 = I
    2 CONTINUE
      IA2 = SIMP(IPOS2,IEL2)
C
      CALL SWAPAR(IEL1,IEL2,SIMP,VOIS,COOR,IA1,IA2,EPS,IRET)
C
      IF ( IRET .NE. -1 ) THEN
C     ---   ON FINIT LE SWAP   ---
C     RAPPEL : NDSDE,REFA1,2,3,REFS1,2,3.
         DO 3 I=1,6
            IS(I,1) = ELEM(I+1,IEL1)
            IS(I,2) = ELEM(I+1,IEL2)
    3    CONTINUE
         ELEM(2,IEL1) = IS(PERMU(2,IPOS2),2)
         ELEM(3,IEL1) = 0
         ELEM(4,IEL1) = IS(PERMU(3,IPOS1),1)
         ELEM(5,IEL1) = IS(PERMU(1,IPOS1)+3,1)
         ELEM(6,IEL1) = IS(PERMU(2,IPOS1)+3,1)
         ELEM(7,IEL1) = IS(PERMU(1,IPOS2)+3,2)
         CALL KALANG(COOR,SIMP(1,IEL1),ANGL(1,IEL1))
C
         ELEM(2,IEL2) = IS(PERMU(2,IPOS1),1)
         ELEM(3,IEL2) = 0
         ELEM(4,IEL2) = IS(PERMU(3,IPOS2),2)
         ELEM(5,IEL2) = IS(PERMU(1,IPOS2)+3,2)
         ELEM(6,IEL2) = IS(PERMU(2,IPOS2)+3,2)
         ELEM(7,IEL2) = IS(PERMU(1,IPOS1)+3,1)
         CALL KALANG(COOR,SIMP(1,IEL2),ANGL(1,IEL2))
C
        DO 4 J=1,3
           IP = SIMP(J,IEL1)
           IFRO(IP) = IEL1
           IP = SIMP(J,IEL2)
           IFRO(IP) = IEL2
    4   CONTINUE
      ELSE
         GO TO 5
      END IF
      IRET = 1
      RETURN
    5 CONTINUE
      IRET = 0
      END
