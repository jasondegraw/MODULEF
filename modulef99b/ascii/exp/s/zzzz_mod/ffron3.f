      REAL FUNCTION FFRON3(ICOU,X,Y,Z)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : FONCTION FFRON3 ( APPELEE PAR SIGEL6 ) ET FOURNIE PAR
C ---   L'UTILISATEUR. (CF. BROCHURE SIGELA)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : INRIA.
C ......................................................................
    1 FORMAT(' LA FONCTION FFRON3 DOIT ETRE ECRITE AVANT L APPEL DU ',/,
     +       ' MODULE SIGELA. CF. DESCRIPTION BROCHURE SIGELA')
      WRITE (IINFO('I'),1)
      CALL ARRET(84)
      FFRON3 = 0.
      END
