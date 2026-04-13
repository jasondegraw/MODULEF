      SUBROUTINE ROTAXX(PX,PY,PZ,VX,VY,VZ,THETA,MAT)
      REAL PX,PY,PZ,VX,VY,VZ,THETA,MAT(4,4)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3BI+
C  BUT :  ROTATION D'UN ANGLE THETA AUTOUR D'UN AXE DEFINI PAR UN
C  ---    POINT (PX PY PZ )  ET UN VECTEUR (VX,VY,VZ)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      COMMON/F3DUM/DUMMAT(4,4)
      REAL DUMMAT
      EXTERNAL ATANG
      REAL ATANG
      REAL PI,DUMMY,DUMMY1,DUM1
      DATA PI/3.141592653/

      IF (THETA.EQ.0.)RETURN
      DUMMY1=-ATANG(VX,VZ)
      CALL TRSLL(-PX,-PY,-PZ,MAT)
      CALL ROTT(2,DUMMY1,MAT)
      DUM1=SQRT(VX**2+VZ**2)
      DUMMY=PI/2.-ATANG(DUM1,VY)
      CALL ROTT(1,DUMMY,MAT)
      CALL ROTT(3,THETA,MAT)
      CALL ROTT(1,-DUMMY,MAT)
      CALL ROTT(2,-DUMMY1,MAT)
      CALL TRSLL(PX,PY,PZ,MAT)
      END
