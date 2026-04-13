      SUBROUTINE  CARRE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3UT+
C  BUT :  TRACE LE CARRE O. 1. Z = 0.
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CALL  MOV3TO(0.,0.,0.)
      CALL  LIN3TO(1.,0.,0.)
      CALL  LIN3TO(1.,1.,0.)
      CALL  LIN3TO(0.,1.,0.)
      CALL  LIN3TO(0.,0.,0.)
      END
