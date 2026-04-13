      SUBROUTINE  LECNTA (NMAI0,NTA)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C
C                *****************
C                * S. P.  LECNTA *
C                *****************
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C BUT :
C -----
C INITIALISER LE COMMUN /TABCOM/
C
C PARAMETRES D'ENTREE :
C ---------------------
C NMAI0: TAB. 'MAI0' DE LA SD MAIL
C NTA: DERNIER TAB. ASSOCIE A LA SD MAIL PAR TANOVO
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PH. CAUSSIGNAC , EPFL , AVRIL 80 .
C ......................................................................
      DIMENSION NMAI0(*),NTA(*)
      COMMON/TABCOM/NBTAB,NBCOL,NENT,NTAM
      NBTAB=NTA(1)
      NBCOL=NTA(2)
      NENT=NTA(3)
      NTAM=NMAI0(32)
      END
