      SUBROUTINE  LIN2OF(DX,DY)
      REAL DX,DY
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : CREE UN SEGMENT DE LONGUEUR DX DY
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
C
      CALL LIN2TO(PLAST2(1)+DX,PLAST2(2)+DY)
      END
