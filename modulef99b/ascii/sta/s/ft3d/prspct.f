      SUBROUTINE PRSPCT(ALPHA,BETA)
      REAL ALPHA,BETA
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : PERSPECTIVE :OBSERVATEUR A L'ORIGINE REGARDANT DANS LE SENS Z<0
C  --- ET AYANT  ALPHA ET BETA  COMME DEMI ANGLE DE VISION EN X ET EN Y
C      DE CES DONNEES ON DEDUIT AUTOMATIQUEMENT UN MASQUE EN 2D
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DOUBLE PRECISION ANG1,ANG2
      include 'data_f3d.ins'
 
      WITHN3(1)=ALPHA
      WITHN3(2)=BETA
      ANG1=ALPHA
      ANG2=BETA
      WITHN3(3)=TAN(ANG1)
      WITHN3(4)=TAN(ANG2)
      CALL MASQU2(-WITHN3(3),WITHN3(3),-WITHN3(4),WITHN3(4))
      FPERS=.TRUE.
      END
