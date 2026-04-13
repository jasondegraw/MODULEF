      SUBROUTINE MOV3OF(DX,DY,DZ)
      REAL DX,DY,DZ
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : DEPLACE L'OUTIL D'UN VECTEUR DX,DY,DZ
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
C
      PLAST(1)=PLAST(1)+DX
      PLAST(2)=PLAST(2)+DY
      PLAST(3)=PLAST(3)+DZ
      END
