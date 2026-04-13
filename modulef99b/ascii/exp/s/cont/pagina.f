      SUBROUTINE PAGINA (TEXTE,FLECHE,CAS)
C
C***********************************************************************
C     BUT : FOURNIR UN RENOUVELLEMENT DE PAGE EN INTERACTIF ET UN TITRE
C           AU DEBUT D'UN CALCUL.
C-----------------------------------------------------------------------
C     PROGRAMMEUR J.-C. LATIL CNRS-LMA, MARSEILLE  NOVEMBRE 1991       :
C-----------------------------------------------------------------------
C
      CHARACTER*80    LIGNE,TEXTE
      LOGICAL         OC
      INTEGER         CAS,FLECHE,PEROKE
      COMMON /CTFAIO/ OC,NCTFA1(4)
      DATA LIGNE /'
     .                            '/
C
      DO 1 I=80,1,-1
      IF (TEXTE(I:I).NE.' ')  THEN
         LONG=I
         GO TO 2
      END IF
    1 CONTINUE
    2 IDEB=40-LONG/2
      DO 3 I=1,LONG
      J=IDEB+I
    3 LIGNE(J:J)=TEXTE(I:I)
C
      IMPRIM = IINFO ('IMPRIMANTE')
      IF (CAS.EQ.1)  THEN
         PEROKE = IINFO ('INTERACTIVITE')
      ELSE
         PEROKE = 0
      END IF
      IF (PEROKE.NE.0)  WRITE (IMPRIM,'(22(/))')
C
      CALL TITOL (FLECHE)
C
      IF (OC)  THEN
         WRITE (IMPRIM,'(10X,60(''*'')/T11,''*'',T70,''*''/T11,''*'',T23
     .,''LABORATORI DE MECANICA E  D''''ACOUSTICA'',T70,''*''/T11,''*'',
     .T34,''CNRS MARSELHA'',T70,''*''/T11,''*'',T24,''COLA  MECANICA E  
     .METODES NUMERICS'',T70,''*''/10X,60(''*'')//)')
         WRITE (IMPRIM,'(A//10X,60(''*''))')  LIGNE
         IF (PEROKE.NE.0)  THEN
            WRITE (IMPRIM,'(//7X,''RESPONSAS POSSIBLAS A LAS QUESTIONS O
     .C/NON : [RETORN, O, O]/[N, N]''/12X,''PER MAI D''''EXPLICAS DAVANT
     . DE RESPONDRE, FAIRE ? E RETORN'')')
         END IF
      ELSE
         WRITE (IMPRIM,'(10X,60(''*'')/T11,''*'',T70,''*''/T11,''*'',T21
     .,''LABORATOIRE DE MECANIQUE ET D''''ACOUSTIQUE'',T70,''*''/T11,''*
     .'',T34,''CNRS MARSEILLE'',T70,''*''/T11,''*'',T21,''EQUIPE  MECANI
     .QUE ET METHODES NUMERIQUES'',T70,''*''/10X,60(''*'')//)')
         WRITE (IMPRIM,'(A//10X,60(''*''))')  LIGNE
         IF (PEROKE.NE.0)  THEN
            WRITE (IMPRIM,'(//8X,''REPONSES POSSIBLES AUX QUESTIONS OUI/
     .NON : [RETOUR, O, O]/[N, N]''/12X,''POUR PLUS DE DETAILS AVANT DE 
     .REPONDRE, FAIRE ? ET RETOUR'')')
         END IF
      END IF
C
      IF (PEROKE.NE.0)  THEN
         CALL BIP (2)
         CALL ESPERE (4.)
         CALL BIP (1)
      END IF
      WRITE (IMPRIM,'(////)')
C
      END
