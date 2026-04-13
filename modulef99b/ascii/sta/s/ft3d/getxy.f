      SUBROUTINE GETXY(X,Y)
      REAL X,Y
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3IN+
C  BUT : RETOURNE X Y EN COORDONNEES ESPACE UTILISATEUR
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
      REAL BIDON(2),A,B,C,D
      INTEGER IBID(1)
C
      BIDON(1)=X
      BIDON(2)=Y
      CALL ITRCTG(2,BIDON(1),BIDON(2),BIDON,IBID,IBID,IBID,' ')
      X=BIDON(1)
      Y=BIDON(2)
C      X=MIN(MAX(X,ONTOI(1)),ONTOI(2))
C      Y=MIN(MAX(Y,ONTOI(3)),ONTOI(4))
      A=(ONTOI(1)-ONTOI(2))/(WITHNI(1)-WITHNI(2))
      B=ONTOI(1)-WITHNI(1)*A
      C=(ONTOI(3)-ONTOI(4))/(WITHNI(3)-WITHNI(4))
      D=ONTOI(3)-WITHNI(3)*C
      X=(BIDON(1)-B)/A
      Y=(BIDON(2)-D)/C
      END
