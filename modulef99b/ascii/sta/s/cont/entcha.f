      SUBROUTINE ENTCHA (NOP0)
C
C=======================================================================
C     BUT : IMPRESSION DU TITRE, DE LA DATE ET DU NOM-CREATEUR D'UNE
C           S.D. NOPO EXISTANTE.
C-----------------------------------------------------------------------
C     AUTEUR  J.-C. LATIL  CNRS-LMA, EQUIPE MMN, FEVRIER 1992          :
C-----------------------------------------------------------------------
C
      INTEGER         NOP0(32)
      COMMON /CTFPAR/ CTFPA1,NOE,NE,CTFPA2(12)
      COMMON /CTFINT/ CTFIN1,NMAT,CTFIN2(9)
C
      IMPRIM = IINFO ('I')
      WRITE (IMPRIM,'(/5X,''S.D. NOPO DE TITRE : '',20A4/19X,''DATE : ''
     .,2A4/8X,''NOM DU CREATEUR : '',6A4)')
     .       (NOP0(I),I=1,20),(NOP0(I),I=21,22),(NOP0(I),I=23,28)
      WRITE (IMPRIM,'(/15X,''NOMBRE D''''ELEMENTS   :'',I10/15X,''NOMBRE
     . DE NOEUDS    :'',I10/15X,''NOMBRE DE MATERIAUX :'',I10/15X,''NIVE
     .AU              :'',I10/)')   NE,NOE,NMAT,NOP0(30)
C
      END
