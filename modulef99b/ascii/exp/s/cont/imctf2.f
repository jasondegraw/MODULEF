      SUBROUTINE IMCTF2 (CTF2)
C
C***********************************************************************
C     BUT : IMPRESSION DU CONTENU DU TABLEAU 2 DE LA S.D. CTFR.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JANVIER 1990                 :
C-----------------------------------------------------------------------
C
      INTEGER      CTF2(12)
C
      IMPRIM = IINFO ('I')
      IF (CTF2(1).LE.0)  THEN
         WRITE (IMPRIM,'(/'' TABLEAU  C T F 2''/1X,16(''-'')/''  PROBLEM
     .E SANS CONTACT (SIMULATION ELASTIQUE)'')')
         RETURN
      END IF
C
      WRITE (IMPRIM,'(/'' TABLEAU  C T F 2''/1X,16(''-'')/''  CARACTERIS
     .TIQUES DU PROBLEME DE CONTACT''//'' NOMBRE DE ZONES  DE CONTACT'',
     .12X,'':'',I6/'' NOMBRE DE NOEUDS DE CONTACT'',12X,'':'',I6)')
     .       CTF2(2),CTF2(1)
C
      IF (CTF2(6).EQ.0)  THEN
         WRITE (IMPRIM,'('' CONTACT SUR UN OBSTACLE FIXE'')')
      ELSE
         WRITE (IMPRIM,'('' CONTACT DE DEUX SOLIDES DEFORMABLES'')')
         WRITE (IMPRIM,'('' NOMBRE DE ZONES DE CONTACT VIS A VIS   :'',I
     .6)')      CTF2(3)
      END IF
      IF (CTF2(7).EQ.0)  THEN
         WRITE (IMPRIM,'('' PROBLEME SANS FROTTEMENT'')')
      ELSE
         WRITE (IMPRIM,'('' PROBLEME AVEC FROTTEMENT'')')
         IF (CTF2(8).EQ.1)  WRITE (IMPRIM,'('' SEUILS DE GLISSEMENT REAC
     .TUALISABLES'')')
      END IF
      IF (CTF2(9).EQ.1)  THEN
         WRITE (IMPRIM,'('' IL EXISTE DES NOEUDS DE CONTACT ''''MIXTES''
     .''''/'' BLOQUES EN CONDITIONS AUX LIMITES'')')
      END IF
C
      END
