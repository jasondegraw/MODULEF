      SUBROUTINE AIGQUA(NE,NP,LISTE,SIMP,ELEM,VOIS,COOR,ANGL,
     +                  IFRO,IRET,NEMAX)
C   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : SWAPPER 2 TRIANGLES PARMI 4
C   ---   POUR AMELIORER LES ANGLES.
C   INPUT  : NE,NP,SIMP,ELEM,VOIS,COOR,ANGL
C   OUTPUT : IRET : 1 SI OK, 0 SINON (ON N'A RIEN FAIT DANS CE CAS)
C            ELEM,SIMP,VOIS,ANGL
C   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : P.L. GEORGE INRIA 1990
C   .................................................................
      INTEGER  ELEM(7,NEMAX),SIMP(3,NEMAX),VOIS(3,NEMAX),IFRO(*),
     +         LISTE(*)
      REAL COOR(2,*),ANGL(3,NEMAX)
C
      INTEGER IS1,IS2,IS3,IEL1,IEL2,IRET,JRET
      REAL VOL,EPS
C
      IRET = 0
      IEL1 = LISTE(1)
      IS1 = SIMP(1,IEL1)
      IS2 = SIMP(2,IEL1)
      IS3 = SIMP(3,IEL1)
      CALL TRISUR(COOR(1,IS1),COOR(1,IS2),COOR(1,IS3),VOL)
      EPS  = VOL / 1000.
C
      IEL1 = LISTE(1)
      IEL2 = LISTE(2)
      CALL AIGSWA(NE,NP,IEL1,IEL2,SIMP,ELEM,VOIS,COOR,ANGL,EPS,
     +            IFRO,JRET,NEMAX)
      IF ( JRET .EQ. 1 ) GO TO 1
      IEL1 = LISTE(1)
      IEL2 = LISTE(4)
      CALL AIGSWA(NE,NP,IEL1,IEL2,SIMP,ELEM,VOIS,COOR,ANGL,EPS,
     +            IFRO,JRET,NEMAX)
      IF ( JRET .EQ. 1 ) GO TO 1
      IEL1 = LISTE(2)
      IEL2 = LISTE(3)
      CALL AIGSWA(NE,NP,IEL1,IEL2,SIMP,ELEM,VOIS,COOR,ANGL,EPS,
     +            IFRO,JRET,NEMAX)
      IF ( JRET .EQ. 1 ) GO TO 1
      IEL1 = LISTE(3)
      IEL2 = LISTE(4)
      CALL AIGSWA(NE,NP,IEL1,IEL2,SIMP,ELEM,VOIS,COOR,ANGL,EPS,
     +            IFRO,JRET,NEMAX)
      IF ( JRET .EQ. 1 ) GO TO 1
      RETURN
    1 CONTINUE
      IRET = 1
      END
