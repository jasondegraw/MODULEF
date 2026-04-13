      SUBROUTINE  LIN3OF(DX,DY,DZ)
      REAL DX,DY,DZ
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : CREE UN SEGMENT DE LA POSITION COURANTE AU POINT DEFINI
C  ---   PAR LE VECTEUR DX DY DZ DEPUIS CETTE POSITION
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
C
      CALL LIN3TO(PLAST(1)+DX,PLAST(2)+DY,PLAST(3)+DZ)
      END
