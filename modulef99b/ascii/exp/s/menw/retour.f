      SUBROUTINE RETOUR(NR,*)
C ======================================================================
C BUT : PREPARE LE RETOUR VERS LE PERE DE L'INTERACTIF
C ======================================================================
C ENTREE : NR = NOMBRE DE RETOUR RESTANT
C FONCTION :
C     SI IL FAUT ENCORE DESCENDRE --> RETURN (NORMAL)
C     SI IL FAUT RESTER (NR=0) --> RETURN 1
C ======================================================================
C PROGRAMMEUR : ARDESHIR GOLGOLAB  INRIA AVRIL 1988
C ======================================================================
C
      IF ( NR .EQ. 0 ) THEN
         RETURN 1
      ELSE IF ( NR .GT. 0 ) THEN
            NR = NR - 1
            CALL SUBARB(1)
            RETURN
      ELSE
         CALL TILT
      ENDIF
      END
