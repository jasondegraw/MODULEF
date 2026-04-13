      SUBROUTINE HACHUN(NCGE,CX,CY,ANG,DIST)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRACE DES HACHURES DANS UN TRIANGLE OU UN QUADRANGLE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C  --------------------
C  NCGE      : CODE DE L'ELEMENT
C  CX,CY     : COORDONNEES DES 3 OU 4 POINTS DE L'ELEMENT
C  ANG       : ANGLE EN RADIANS ENTRE L'AXE DES X ET LES HACHURES
C  DIST      : DISTANCE ENTRE 2 HACHURES
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMAUR : F.PISTRE    INRIA       JANVIER 1983
C  ....................................................................
      DIMENSION CX(*),CY(*),CX1(3),CY1(3)
C
      IF ( NCGE .EQ. 3 ) THEN
         CALL HACHU3(CX,CY,ANG,DIST)
         RETURN
      ELSE IF (NCGE .EQ. 4 ) THEN
         CALL HACHU3(CX,CY,ANG,DIST)
         CX1(1) = CX(1)
         CX1(2) = CX(3)
         CX1(3) = CX(4)
         CY1(1) = CY(1)
         CY1(2) = CY(3)
         CY1(3) = CY(4)
         CALL HACHU3(CX1,CY1,ANG,DIST)
      ELSE
      END IF
      END
