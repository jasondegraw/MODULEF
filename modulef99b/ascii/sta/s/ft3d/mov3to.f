      SUBROUTINE MOV3TO(X,Y,Z)
      REAL X,Y,Z
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : DEPLACE L'OUTIL AU POINT DE COORDONNEES X Y Z
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
C
      PLAST(1)=X
      PLAST(2)=Y
      PLAST(3)=Z
      END
