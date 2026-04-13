      FUNCTION INCAPA(NOM,CAR,ICAR)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :   REMPLACER LE ICAR-IEME CARACTERE DE NOM PAR CAR
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PATRICK LAUG ; INRIA (3) 954 90 20 POSTE 3508
C  ...................................................................
      CHARACTER NOM*4, CAR*1, BUFFER*4
      BUFFER = NOM
      BUFFER(ICAR:ICAR) = CAR
      READ (BUFFER,'(A4)') I
      INCAPA = I
      END
