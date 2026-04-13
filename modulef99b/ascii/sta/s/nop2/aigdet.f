      SUBROUTINE AIGDET(NE,NP,LISTE,P,SIMP,ELEM,VOIS,COOR,ANGL,
     +                  IFRO,IRET,NEMAX)
C   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : DETRUIRE LE POINT P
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
      INTEGER P,IPOS(3),IS(3,3),IV(3,3),IREF(6,3)
      INTEGER  PERMU(3,3)
      DATA PERMU/ 1,2,3,  2,3,1,  3,1,2/
C
      IRET = 0
      NDSDE = ELEM(1,LISTE(1))
      DO 1 J=2,3
         IEL = LISTE(J)
         NDSDE1 = ELEM(1,IEL)
         IF ( NDSDE1 .NE. NDSDE ) THEN
            RETURN
         END IF
    1 CONTINUE
C
C      IPOS1 = 0
      DO 3 I=1,3
         IEL = LISTE(I)
         DO  2 J=1,3
             IF ( P .EQ. SIMP(J,IEL) ) IPOS(I) = J
    2    CONTINUE
    3 CONTINUE
C
      DO 5 I=1,3
         IEL  = LISTE(I)
         JPOS = IPOS(I)
         DO 4 J=1,3
            IS(J,I)     = SIMP(PERMU(J,JPOS),IEL)
            IV(J,I)     = VOIS(PERMU(J,JPOS),IEL)
            IREF(J,I)   = ELEM(PERMU(J,JPOS)+1,IEL)
            IREF(J+3,I) = ELEM(PERMU(J,JPOS)+4,IEL)
    4    CONTINUE
         SIMP(1,IEL) = 0
    5 CONTINUE
C     ---   LES SOMMETS  ---
      IEL = LISTE(1)
      SIMP(1,IEL) = IS(2,1)
      SIMP(2,IEL) = IS(3,1)
      IP = IS(2,2)
      JPOS = 2
      IF ( IP .EQ. SIMP(1,IEL) .OR. IP  .EQ. SIMP(2,IEL) ) THEN
         IP = IS(3,2)
         JPOS = 3
      END IF
      SIMP(3,IEL) = IP
C    ---   LES VOISINS  DE L'ELEMENT   ---
      JEL2 = 2
      JEL3 = 3
      IF ( JPOS .EQ. 2 ) THEN
         JEL2 = 3
         JEL3 = 2
      END IF
      VOIS(1,IEL) =  IV(1,JEL2)
      VOIS(2,IEL) =  IV(1,JEL3)
      VOIS(3,IEL) =  IV(1,1)
C    ---  SENS INVERSE   ---
      DO 8 J=1,3
         IELV = IV(1,J)
         IF ( IELV .NE. 0 ) THEN
            DO 7 K =1,3
               JELV = VOIS(K,IELV)
               DO 6 KK=1,3
                  IF ( JELV .EQ. LISTE(KK) ) THEN
                     VOIS(K,IELV) = IEL
                     GO TO 7
                  END IF
    6          CONTINUE
    7       CONTINUE
         END IF
    8 CONTINUE
C    ---   LES REFERENCES   ---
      ELEM(2,IEL) =  IREF(1,JEL2)
      ELEM(3,IEL) =  IREF(1,JEL3)
      ELEM(4,IEL) =  IREF(1,1)
      ELEM(5,IEL) =  IREF(4,1)
      ELEM(6,IEL) =  IREF(5,1)
      ELEM(7,IEL) =  IREF(3+JPOS,JEL2)
      CALL KALANG(COOR,SIMP(1,IEL),ANGL(1,IEL))
C     ---   IFRO   ---
      DO 9 J=1,3
        IP = SIMP(J,IEL)
        IFRO(IP) = IEL
    9 CONTINUE
      IFRO(P) = 0
C     --  NE MIS A JOUR DANS AIGUN2 --
C      NP = NP - 1  A FAIRE A LA FIN EN COMPACTANT
      IRET = 1
      END
