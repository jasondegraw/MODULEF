      SUBROUTINE TANOV3 (M,NOE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C                   ****************
C                   * S. P. TANOV3 *
C                   ****************
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C BUT :
C -----
C MODIFIER LES TAB. 'MAIO' , 'MAI1' ; REMPLIR LE DERNIER TABLEAU ASSOCIE
C A LA SD MAIL , DE NOM /NTA , CONTENANT LE COOMUN TABCOM
C
C PARAMETRES D'ENTREE :
C ---------------------
C M: SUPER-TABLEAU
C NOE: NB DE NOEUDS DU MAILLAGE
C
C REMARQUE :
C ----------
C LE COMMUN /TABCOM/ DOIT ETRE INITIALISE AVANT EXECUTION
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PH. CAUSSIGNAC , EPFL , AVRIL 80 .
C ......................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*)
      COMMON/ALMAIL/NEMAIL,NMAI0,IAMAI0,N1,NMAI1,IAMAI1,LMAI1,NN(60)
      COMMON/TABCOM/NBTAB,NBCOL,NENT,NTAM
C
C     MODIFIER 'MAI0'
C
      IA=IAMAI0+30
      M(IA)=M(IA)+1
      NTAM=M(IA+1)
      M(IA+1)=NTAM+4+NBTAB
C
C     MODIFICATION DE 'MAI1'
C
      IF (NTAM.EQ.0) GOTO 1
      IA=IAMAI1
      L=LMAI1
      LMAI1=L+22*(NBTAB+4)
      IAMAI1=0
      NOMT=ICHAR4('ZZZZ')
      CALL  READRE (1,CHAR4(NOMT),IAMAI1,LMAI1,M,NSORTI)
      DO 10 I=1,L
   10 M(IAMAI1+I-1)=M(IA+I-1)
      CALL  TUER (CHAR4(NMAI1),M)
      CALL RENOMM (CHAR4(NOMT),CHAR4(NMAI1),IAMAI1,LMAI1,M)
      GOTO 2
    1 LMAI1=22*(NBTAB+3)
      IAMAI1=0
      CALL READRE (1,CHAR4(NMAI1),IAMAI1,LMAI1,M,NSORTI)
    2 IA=IAMAI1-1
      J=22*NTAM+IA
      CALL TROUVE (NTT,'/NOE',IA1,L,NUM,M)
      M(J+1)=ICHAR4('/NOE')
      M(J+2)=IA1
      M(J+3)=L
      M(J+4)=1
      M(J+5)=ICHAR4('TAB.')
      M(J+6)=ICHAR4(' DES')
      M(J+7)=ICHAR4(' NOE')
      M(J+8)=ICHAR4('UDS ')
      M(J+9)=ICHAR4('DE C')
      M(J+10)=ICHAR4('HAQU')
      M(J+11)=ICHAR4('E EL')
      M(J+12)=ICHAR4('.   ')
      DO 6 K=1,10
    6 M(J+12+K)=ICHAR4('    ')
      J=J+22
      CALL TROUVE (NTT,'/ARE',IA1,L,NUM,M)
      M(J+1)=ICHAR4('/ARE')
      M(J+2)=IA1
      M(J+3)=L
      M(J+4)=1
      M(J+5)=ICHAR4('TAB.')
      M(J+6)=ICHAR4(' DES')
      M(J+7)=ICHAR4(' ARE')
      M(J+8)=ICHAR4('TES ')
      M(J+9)=ICHAR4('DES ')
      M(J+10)=ICHAR4('EL. ')
      M(J+11)=ICHAR4('FRON')
      M(J+12)=ICHAR4('T.  ')
      DO 7 K=1,10
    7 M(J+12+K)=ICHAR4('    ')
      J=J+22
      CALL TROUVE (NTT,'/NFR',IA1,L,NUM,M)
      M(J+1)=ICHAR4('/NFR')
      M(J+2)=IA1
      M(J+3)=L
      M(J+4)=1
      M(J+5)=ICHAR4('TAB.')
      M(J+6)=ICHAR4(' DES')
      M(J+7)=ICHAR4(' NOE')
      M(J+8)=ICHAR4('UDS ')
      M(J+9)=ICHAR4('FRON')
      M(J+10)=ICHAR4('TALI')
      M(J+11)=ICHAR4('ERS ')
      DO 8 K=1,11
    8 M(J+11+K)=ICHAR4('    ')
      I1=NTAM+4
      I2=NTAM+NBTAB+3
      K=0
      NOMS=ICHAR4('/TAB')
      DO 3 I=I1,I2
      K=K+1
      J=22*(I-1)+IA
C
C     ADRESSER LE I-EME TAB. ASSOCIE
C
      NOMT=INCANO (CHAR4(NOMS),K,4)
      IA1=0
      CALL READRE (1,CHAR4(NOMT),IA1,NOE,M,NSORTI)
C
C     REMPLIR 'MAI1'
C
      M(J+1)=NOMT
      M(J+2)=IA1
      M(J+3)=NOE
      M(J+4)=1
      M(J+5)=ICHAR4('LIST')
      M(J+6)=ICHAR4('E DE')
      M(J+7)=ICHAR4('S VO')
      M(J+8)=ICHAR4('ISIN')
      M(J+9)=ICHAR4('S   ')
      DO 4 KK=1,13
    4 M(J+9+KK)=ICHAR4('    ')
    3 CONTINUE
      J=22*I2+IA
C
C     ADRESSER /NTA , FINIR DE REMPLIR 'MAI1'
C
      IA1=0
      CALL READRE (1,'/NTA',IA1,3,M,NSORTI)
      M(J+1)=ICHAR4('/NTA')
      M(J+2)=IA1
      M(J+3)=3
      M(J+4)=1
      M(J+5)=ICHAR4('NBTA')
      M(J+6)=ICHAR4('B,NB')
      M(J+7)=ICHAR4('COL,')
      M(J+8)=ICHAR4('NENT')
      DO 5 K=1,14
    5 M(J+8+K)=ICHAR4('    ')
C
C     REMPLIR LE TAB. /NTA
C
      M(IA1)=NBTAB
      M(IA1+1)=NBCOL
      M(IA1+2)=NENT
      END
