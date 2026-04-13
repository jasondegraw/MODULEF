      SUBROUTINE DOBFLU(M,I1,I2,NCOD,NRECH)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : POUR NRECH =1 VERIFIER QUE L ELEMENT I1 I2 EST EN BIBLIOTHEQUE
C  ---      ET CALCUL DU  CODE (NCOD)
C        POUR NRECH =2 APPELLE LES S.P. DECRIVANT LES TYPES D ELEMENT DE
C           LA BIBLIOTHEQUE FLUIDE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRE D ENTREE :
C  ------------------
C  M  : SUPER TABLEAU DE TRAVAIL
C  I1,I2 : NOM DE L ELEMENT
C  NRECH : VOIR DESCRIPTION DU BUT
C  PARAMETRE D ENTREE OU SORTIE :
C  ----------------------------
C  NCOD : NUMERO DE CODE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :
C  .....................................................................
      PARAMETER (LNB=4)
      INTEGER M(*)
      CHARACTER*4 CHAR4
      CHARACTER*8 TYPELE,NB(LNB)
      DATA NB /'TRIA2P1D','TRIA2P2D','TRAX2P1D','QUAD2Q29'/
 2000 FORMAT(' %% ERREUR DOBFLU : L ELEMENT ',2A4,' N EST PAS DANS LA BI
     +BLIOTHEQUE FLUI'/)
C
      GO TO (1,6) NRECH
    1 TYPELE = CHAR4(I1) // CHAR4(I2)
      DO 5  I=1,LNB
         IF (TYPELE .EQ. NB(I)) GOTO 4
    5 CONTINUE
C     LE TYPE DE L'ELEMENT N'EST PAS EN BIBLIOTHEQUE
      WRITE (IINFO('I'),2000) I1,I2
      STOP
    4 NCOD = 300000 + I
      RETURN
C
C NRECH=2
C     RECHERCHE DES ELEMENTS 1 PAR 1
    6 GO TO (10,20,30,40),NCOD
   10 CALL FD2P1D(M)
      RETURN
   20 CALL FD2P2D(M)
      RETURN
   30 CALL FDAP1D(M)
      RETURN
   40 CALL FD2Q29(M)
      END
