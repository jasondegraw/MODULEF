      SUBROUTINE DOBELN(M,I1,I2,NCOD,NRECH)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : POUR NRECH =1 VERIFIER QUE L ELEMENT I1I2 EST EN BIBLIOTHEQUE
C  ---     ET CALCUL DU NUMERO DE CODE (NCOD)
C        POUR  NRECH =2 APPELLE LES S.P. DECRIVANT LES TYPES D ELEMENT
C          EN ELASTICITE NON LINEAIRE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRE D ENTREE :
C  ------------------
C  M      : SUPER-TABLEAU DE TRAVAIL
C  I1,I2  : NOM DU TYPE D ELEMENT (2A4)
C  NRECH : VOIR DESCRIPTION DU BUT
C  NCOD  :           '
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : MARINA VIDRASCU INRIA  AVRIL 1983
C  ....................................................................
      PARAMETER (LNB=6)
      INTEGER M(*)
      CHARACTER*4 CHAR4
      CHARACTER*8 TYPELE,NB(LNB)
      DATA NB /'QUAD2Q1D','TRIA7NOE','HEXA3Q1D','TETR9NOE','QUADAQ1D',
     +         'TRIAA7NO'/
 2000 FORMAT(' %% ERREUR DOBELN : L ELEMENT ',2A4,' N EST PAS DANS LA BI
     +BLIOTHEQUE ELNL'/)
C
      GO TO (1,6,6) NRECH
    1 TYPELE = CHAR4(I1) // CHAR4(I2)
      DO 5  I=1,LNB
         IF (TYPELE .EQ. NB(I)) GOTO 4
    5 CONTINUE
C     LE TYPE DE LELEMENT N EST PAS EN BIBLIOTHEQUE
   90 WRITE (IINFO('I'),2000) I1,I2
      STOP
    4 NCOD = 400000 + I
      RETURN
C
C     AIGUILLAGE DES ELEMENTS 1 PAR 1
    6 GO TO (10,20,30,40,50,60),NCOD
   10 CALL ND2Q1D(M,NRECH)
      RETURN
   20 CALL ND7NOE(M,NRECH)
      RETURN
   30 CALL ND3Q1D(M,NRECH)
      RETURN
   40 GOTO 90
   50 CALL NDAQ1D(M,NRECH)
      RETURN
   60 CALL NDA7NO(M,NRECH)
      END
