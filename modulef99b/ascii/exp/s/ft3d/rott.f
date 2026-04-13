      SUBROUTINE ROTT(I,BETA,MAT)
      INTEGER I
      REAL BETA,MAT(4,4)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3BI+
C  BUT : MATRICE DE ROTATION D'ANGLE BETA / L'AXE I ( 1 = OX .. )
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      COMMON/F3DUM/DUMMAT(4,4)
      REAL DUMMAT
      REAL SINUS,COSINU
      DOUBLE PRECISION ALPHA,DBETA,DPI
      DATA DPI/6.28318530717959/
C
      IF(BETA.EQ.0.)RETURN
      DBETA=BETA
      ALPHA = MOD(DBETA,DPI)
      COSINU=COS(ALPHA)
      SINUS=SIN(ALPHA)
      CALL  MATUNI(DUMMAT)
      GOTO(1,2,3),I
1     CONTINUE
C     ROTX
      DUMMAT(2,2)=COSINU
      DUMMAT(3,3)=COSINU
      DUMMAT(3,2)=SINUS
      DUMMAT(2,3)=-SINUS
      GOTO  10
2     CONTINUE
C     ROTY
      DUMMAT(1,1)=COSINU
      DUMMAT(3,3)=COSINU
      DUMMAT(1,3)=SINUS
      DUMMAT(3,1)=-SINUS
      GOTO  10
3     CONTINUE
C     ROTZ
      DUMMAT(2,2)=COSINU
      DUMMAT(1,1)=COSINU
      DUMMAT(2,1)=SINUS
      DUMMAT(1,2)=-SINUS
10    CONTINUE
      CALL PRDMAT(DUMMAT,MAT)
      END
