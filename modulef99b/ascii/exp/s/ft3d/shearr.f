      SUBROUTINE SHEARR(A,B,C,MAT)
      REAL A,B,C,MAT(4,4)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3BI+
C  BUT : MATRICE DE CISAILLEMENT
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      COMMON/F3DDUM/DUMMAT(4,4)
      REAL DUMMAT
C
C     X'=X+B*Y+C*Z
C     Y'=A*X+Y+C*Z
C     Z'=A*X+B*Y+Z
C
      CALL MATUNI(DUMMAT)
      DUMMAT(1,2)=B
      DUMMAT(1,3)=C
      DUMMAT(2,1)=A
      DUMMAT(2,3)=C
      DUMMAT(3,1)=A
      DUMMAT(3,2)=B
      CALL PRDMAT(DUMMAT,MAT)
      END
