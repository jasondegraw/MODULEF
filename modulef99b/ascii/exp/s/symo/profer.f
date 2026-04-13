      SUBROUTINE PROFER(PRNM,LPRNM,PREX,LPR,LEX,
     +                  NMBI,LNMBI,PRBI,LPRBI,PILE,LPILE,TRAV,LTRAV)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : FERMETURE TRANSITIVE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PREX : TABLEAU CREE PAR PRORES (VOIR CE SP)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P. LAUG - INRIA - AVRIL 85
C  ...................................................................
      IMPLICIT INTEGER (A-Z)
      INTEGER PRNM(LPRNM),PREX(*),PILE(LPILE),NMBI(LNMBI),
     +   PRBI(LPRBI),TRAV(LTRAV)
      CHARACTER CHOIX*2,NOMFIC*72
C
C CHOIX DU MODE D'UTILISATION
   50 WRITE (*,1000)
      READ (*,'(A)') CHOIX
      IF (CHOIX .EQ. 'A ') THEN
         INSTRU = 1
      ELSE IF (CHOIX .EQ. 'B ') THEN
         INSTRU = 2
      ELSE IF (CHOIX .EQ. 'P ') THEN
         INSTRU = 3
      ELSE IF (CHOIX .EQ. 'BP') THEN
         INSTRU = 4
      ELSE IF (CHOIX .EQ. 'F ') THEN
         INSTRU = 5
      ELSE IF (CHOIX .EQ. '  ') THEN
         RETURN
      ELSE
         WRITE (*,2000) CHOIX
         GOTO 50
      END IF
      IF (INSTRU.NE.1) THEN
         DO 60 I = 1,LTRAV
   60    TRAV(I) = 0
      END IF
C
C BASE DE CHAQUE SOUS-TABLEAU
      BPR = 0
      BEX = BPR + LPR
      BCO = BEX + LEX
C
C LECTURE IPR
   10 CALL PROREC('PROCEDURE',PRNM,LPRNM,IPR,0)
      IF (IPR.EQ.0) GOTO 900
C
C PROCEDURE RECURSIVE VISU(IPR)
      IPILE = 1
   20 GOTO (21,22,23,23,23),INSTRU
   21 CALL PROIMA(IPILE,IPR,PRNM,TRAV,LTRAV)
      GOTO 29
   22 TRAV(PRBI(IPR)) = IPILE
      GOTO 29
   23 TRAV(IPR) = IPILE
   29 CONTINUE
C
C BOUCLE SUR LES CONNECTEURS DE IPR
      PILE(IPILE) = PREX(BPR+IPR)
  100 IF (PILE(IPILE).LE.BCO) GOTO 310
C
C A QUEL EX APPARTIENT CE CONNECTEUR ?
      PEX = PREX(PILE(IPILE)+1)
  200 IF (PEX.LE.BCO) GOTO 300
      PEX = PREX(PEX+1)
      GOTO 200
C
C APPEL RECURSIF VISU(PEX-BEX)
  300 IPILE = IPILE + 1
      IF (IPILE.GT.LPILE) THEN
         WRITE (*,3000)
         GOTO 10
      END IF
      IPR = PEX-BEX
      GOTO 20
C
C RETOUR DE L'APPEL RECURSIF
  310 IPILE = IPILE - 1
      IF (IPILE.LE.0) THEN
         IF (INSTRU.EQ.1) CALL PROIMA(IPILE,IPR,PRNM,TRAV,LTRAV)
         GOTO 10
      END IF
      PILE(IPILE) = PREX(PILE(IPILE))
      GOTO 100
C
C IMPRESSION FINALE
  900 GOTO (50,920,930,940,950),INSTRU
C
  920 WRITE (*,4000)
      DO 921 I = 1, LNMBI/2
         IF (TRAV(I).NE.0) CALL PROIMN(2,NMBI(2*I-1))
  921 CONTINUE
      GOTO 990
C
  930 WRITE (*,5000)
      DO 931 I = 1, LPRNM/2
         IF (TRAV(I).NE.0) CALL PROIMN(2,PRNM(2*I-1))
  931 CONTINUE
      GOTO 990
C
  940 WRITE (*,6000)
      DO 941 I = 1, LPRNM/2
         IF (TRAV(I).EQ.0) GOTO 941
         CALL PROIMN(2,NMBI(2*PRBI(I)-1))
         CALL PROIMN(2,PRNM(2*I-1))
  941 CONTINUE
      GOTO 990
C
  950 WRITE (*,7000)
      READ (*,*) NOMFIC
      CALL TRUNIT(NFIC)
      CALL OUVRIS(NFIC,NOMFIC,' ',0)
      DO 951 I = 1, LPRNM/2
         IF (TRAV(I).NE.0) WRITE (NFIC,'(2A4,'', '',2A4)')
     +   NMBI(2*PRBI(I)-1), NMBI(2*PRBI(I)), PRNM(2*I-1), PRNM(2*I)
  951 CONTINUE
      CLOSE (NFIC)
      GOTO 50
C
  990 CALL PROIMN(5,PRNM)
      GOTO 50
C
C1000 FORMAT (/' SELECTED OPTION :'/                                    #GB
C    +   '    A          TREE OF PROCEDURES'/                           #GB
C    +   '    B          TABLE OF LIBRARIES'/                           #GB
C    +   '    P          TABLE OF PROCEDURES'/                          #GB
C    +   '    BP         TABLE OF LIBRARIES + PROCEDURES'/              #GB
C    +   '    F          FILE  OF LIBRARIES + PROCEDURES'/              #GB
C    +   '    (RETURN)   QUIT')                                         #GB
C2000 FORMAT(/'OPTION NOT AVAILABLE : ',A)                              #GB
C3000 FORMAT(/'OVERFLOW OF STACK' )                                     #GB
C4000 FORMAT(/' LIBRARIES :'/)                                          #GB
C5000 FORMAT(/' PROCEDURES :'/)                                         #GB
C6000 FORMAT(/' LIBRARIES + PROCEDURES :'/)                             #GB
C7000 FORMAT(' NAME OF OUTPUT FILE ?')                                  #GB
C                                                                       #GB
C
 1000 FORMAT (/' OPTION CHOISIE : '/                                    #F
     +   '    A          ARBRE DES PROCEDURES'/                         #F
     +   '    B          TABLEAU DES BIBLIOTHEQUES'/                    #F
     +   '    P          TABLEAU DES PROCEDURES'/                       #F
     +   '    BP         TABLEAU DES BIBLIOTHEQUES + PROCEDURES'/       #F
     +   '    F          FICHIER DES BIBLIOTHEQUES + PROCEDURES'/       #F
     +   '    (RETURN)   QUITTER')                                      #F
 2000 FORMAT(/'MODE INCONNU : ',A)                                      #F
 3000 FORMAT(/'DEBORDEMENT DE LA PILE' )                                #F
 4000 FORMAT(/' BIBLIOTHEQUES :'/)                                      #F
 5000 FORMAT(/' PROCEDURES :'/)                                         #F
 6000 FORMAT(/' BIBLIOTHEQUES + PROCEDURES :'/)                         #F
 7000 FORMAT(' NOM DU FICHIER DE SORTIE ?')                             #F
                                                                        #F
C
      END
