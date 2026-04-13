      SUBROUTINE ROTAXE(PX,PY,PZ,VX,VY,VZ,THETA)
      REAL PX,PY,PZ,VX,VY,VZ,THETA
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : ROTATION D'ANGLE THETA AUTOUR DE L'AXE DEFINI PAR LE POINT
C  ---   P (X Y Z ) ET LE VECTEUR V ( X Y Z )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      EXTERNAL ATANG
      real atang
      REAL PI,DUM1,DUMMY,DUMMY1
      DATA PI/3.141592653/
C
      IF (THETA.EQ.0.)RETURN
      DUMMY1=-ATANG(VX,VZ)
      CALL TRSL(-PX,-PY,-PZ)
      CALL ROT(2,DUMMY1)
      DUM1=SQRT(VX**2+VZ**2)
      DUMMY=PI/2.-ATANG(DUM1,VY)
      CALL ROT(1,DUMMY)
      CALL ROT(3,THETA)
      CALL ROT(1,-DUMMY)
      CALL ROT(2,-DUMMY1)
      CALL TRSL(PX,PY,PZ)
      END
