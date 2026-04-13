      SUBROUTINE TRIANQ(NUM1,IMAX,JMAX,COORD,ICHOIX,ICOUP)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCULER ICOUP  POUR COUPER LE QUADRILATERE  DE PREMIER
C  ---   SOMMET NUM1 EN DEUX TRIANGLES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PL GEORGE . A HASSIM  1983
C  ...................................................................
      DIMENSION ANGI(4),COORD(2,*),S(4),T(4),NS(4)
C
         IF ( ICHOIX .EQ. 4 ) THEN
            ICOUP = 1
            RETURN
         END IF
         IF ( ICHOIX .EQ. 5 ) THEN
            ICOUP = 2
            RETURN
         END IF
C
         NS(1) = NUM1
         NS(2) = NS(1) + JMAX
         NS(3) = NS(2) + 1
         NS(4) = NS(1) + 1
         IF ( ICHOIX .NE. 0 ) THEN
            IF ( NS(1) .EQ. 1 ) THEN
            ICOUP = 2
            RETURN
            END IF
            IF ( NS(1) .EQ. JMAX - 1 ) THEN
            ICOUP = 1
            RETURN
            END IF
            IF ( NS(1) .EQ.  1 + JMAX * ( IMAX - 2 ) ) THEN
            ICOUP = 1
            RETURN
            END IF
            IF ( NS(1) .EQ.  JMAX * ( IMAX - 1 ) - 1 ) THEN
            ICOUP = 2
            RETURN
            END IF
         END IF
C
         IF ( ICHOIX .EQ. 2 ) THEN
            ICOUP = 1
            RETURN
         END IF
         IF ( ICHOIX .EQ. 3 ) THEN
            ICOUP = 2
            RETURN
         END IF
C
         DO 1 I=1,4
            S(I)  = COORD(1,NS(I))
            T(I)  = COORD(2,NS(I))
    1    CONTINUE
         PI  = 3.1415926
         CALL ANGLE2(ANGI(1),S(1),S(4),S(2),T(1),T(4),T(2))
         CALL ANGLE2(ANGI(3),S(3),S(2),S(4),T(3),T(2),T(4))
         CALL ANGLE2(ANGI(4),S(4),S(3),S(1),T(4),T(3),T(1))
         ANGI(2) = 2.*PI - ANGI(1) - ANGI(3) - ANGI(4)
         TETA = ANGI(1)
         KK = 1
         DO 2 II=2,4
            IF ( (ANGI(II) + 1.E-03 ) .LE. TETA ) GO TO 2
            KK   = II
            TETA = ANGI(II)
    2    CONTINUE
         GO TO (20,10,20,10),KK
   10    ICOUP = 1
         RETURN
   20    ICOUP = 2
      END
