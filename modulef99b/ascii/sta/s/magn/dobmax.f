      SUBROUTINE DOBMAX(M,I1,I2,NCOD,NRECH)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : SI NRECH = 1
C  ---      CALCULER LE NUMERO DE CODE DE L ELEMENT ET VERIFIER QU' IL
C           EST BIEN EN BIBLIOTHEQUE
C        SI NRECH = 2
C           APPELER LES SOUS PROGRAMMES DECRIVANT LES TYPES D ELEMENT
C           A PARTIR DU NUMERO DE CODE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRE D ENTREE :
C  ------------------
C  M      : SUPER-TABLEAU DE TRAVAIL
C  I1,I2  : NOM DU TYPE D ELEMENT (2A4)
C  NRECH  : VOIR DESCRIPTION DU BUT
C  PARAMETRE D ENTREE OU SORTIE :
C  ----------------------------
C  NCOD   : NUMERO DE CODE DE L ELEMENT
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : DANIELE LEROY IRIA 954 90 20 VERSION 1985
C  ...................................................................
      PARAMETER (LNB=4)
      INTEGER M(*)
      CHARACTER*4 CHAR4
      CHARACTER*8 TYPELE,NB(LNB)
      DATA NB /
     *   'TRIAMAP1','TRIAMAM1','TETR3MT1','TRIAMMAZ'
     *             /
 2000 FORMAT(' %% ERREUR DOBMAX : L ELEMENT ',2A4,' N EST PAS DANS',
     *' LA BIBLIOTHEQUE MAXW'/)
C
      GOTO (1,6) NRECH
    1 TYPELE = CHAR4(I1) // CHAR4(I2)
      DO 5  I=1,LNB
        IF (TYPELE .EQ. NB(I)) GOTO 4
    5 CONTINUE
C     LE TYPE DE LELEMENT N EST PAS EN BIBLIOTHEQUE
 1111 WRITE (IINFO('I'),2000) I1,I2
      STOP
C
    4 NCOD=500000+I
      RETURN
C
C NRECH=2
C
    6 I=NCOD
C
C     RECHERCHE DES ELEMENTS PAR PAQUETS DE 10
      IPP=(I-1)/10
      IP1=IPP+1
      GO TO (9),IP1
C
C     RECHERCHE DES ELEMENTS 1 PAR 1
C
    9 GO TO (10,20,30,40,1111,1111),I
   10 CALL MDMAP1(M)
      RETURN
   20 CALL MDMAM1(M)
      RETURN
   30 CALL MD3MT1(M)
      RETURN
   40 CALL MDMMAZ(M)
      RETURN
      END
