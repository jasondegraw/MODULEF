      SUBROUTINE MOV2OF(DX,DY)
      REAL DX,DY
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : DEPLACE L'OUTIL D'UN VECTEUR DX DY
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
C   
      PLAST2(1)=PLAST2(1)+DX
      PLAST2(2)=PLAST2(2)+DY
      END
