      SUBROUTINE GETXYC(X,Y,IC)
      REAL X,Y
      CHARACTER*1 IC
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3IN+
C  BUT : COMME GETXY PLUS RETOURNE IC
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
      REAL BIDON(2),A,B,C,D
      INTEGER IBID(1)
C
      BIDON(1)=X
      BIDON(2)=Y
      CALL ITRCTG(3,BIDON(1),BIDON(2),BIDON,IBID,IBID,IBID,IC)
      X=BIDON(1)
      Y=BIDON(2)
C      X=MIN(MAX(X,ONTOI(1)),ONTOI(2))
C      Y=MIN(MAX(Y,ONTOI(3)),ONTOI(4))
      A=(ONTOI(1)-ONTOI(2))/(WITHNI(1)-WITHNI(2))
      B=ONTOI(1)-WITHNI(1)*A
      C=(ONTOI(3)-ONTOI(4))/(WITHNI(3)-WITHNI(4))
      D=ONTOI(3)-WITHNI(3)*C
      X=(X-B)/A
      Y=(Y-D)/C
      END
