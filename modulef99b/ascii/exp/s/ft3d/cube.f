      SUBROUTINE CUBE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3UT+
C  BUT : TRACE LE CUBE 0. 1.
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CALL  MOV3TO(0.,0.,0.)
      CALL  LIN3TO(1.,0.,0.)
      CALL  LIN3TO(1.,1.,0.)
      CALL  LIN3TO(0.,1.,0.)
      CALL  LIN3TO(0.,0.,0.)
      CALL  MOV3TO(0.,0.,1.)
      CALL  LIN3TO(1.,0.,1.)
      CALL  LIN3TO(1.,1.,1.)
      CALL  LIN3TO(0.,1.,1.)
      CALL  LIN3TO(0.,0.,1.)
      CALL  LIN3TO(0.,0.,0.)
      CALL  MOV3TO(1.,0.,0.)
      CALL  LIN3TO(1.,0.,1.)
      CALL  MOV3TO(1.,1.,0.)
      CALL  LIN3TO(1.,1.,1.)
      CALL  MOV3TO(0.,1.,0.)
      CALL  LIN3TO(0.,1.,1.)
      END
