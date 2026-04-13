      SUBROUTINE CTYTAE(M,NFTAE,NITAE,NFTAES,NITAES)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRANSFORMER UNE S.D. TAE REELLE SIMPLE PRECISION EN
C  ---   DOUBLE PRECISION OU LE CONTRAIRE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  M      : SUPER-TABLEAU DE TRAVAIL
C  NFTAE  : NUMERO FICHIER DE LA S.D.E. TAE  ICI TOUJOURS > 0
C  NITAE  : NIVEAU DE LA S.D.E. TAE
C  NFTAES : NUMERO FICHIER DE LA S.D.S. TAE  ICI TOUJOURS > 0
C  NITAES : NIVEAU DE LA S.D.S. TAE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A.PERRONNET LAN 189 ET IRIA PARIS DECEMBRE 1978
C  .....................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*),NZTAE(22),JEQUI(2)
      DOUBLE PRECISION DEQUI
      COMMON/TRAVA1/NX(28),LONREE,IMPRE,IFILL(3)
      COMMON/TRAVAI/IM,LM,NOMTAB,NNN,N1020(1020)
      COMMON/ALTAE/NETAE,NTAE0,IATAE0,LTAE0,NTAE1,IATAE1,LTAE1,
     +                   NTAE2,IATAE2,LTAE2,NTAE3,IATAE3,LTAE3,
     +                   NTAE4,IATAE4,LTAE4,NTAE5,IATAE5,LTAE5,
     +                   NTAE6,IATAE6,LTAE6
      EQUIVALENCE (NETAE,NZTAE(1)),(IEQUI,XEQUI),(JEQUI,DEQUI)
   50 FORMAT(1X,78('&')/' MODULE CTYTAE : ',20A4/1X,78('&')/)
   55 FORMAT(' %% ERREUR CTYTAE : NFTAE DOIT ETRE > 0 ',/)
   81 FORMAT(' %% ERREUR CTYTAE : LES NIVEAUX DOIVENT ETRE DIFFERENTS'
     + ,/)
  103 FORMAT(' S.D.E TAE  SUR LE FICHIER  (NFTAE)  :',I6,/,
     +       '            DE NIVEAU       (NITAE)  :',I6,/,
     +       '            DE TYPE         (NTYP)   :',I6,/,
     +       ' S.D.S TAE  SUR LE FICHIER  (NFTAES) :',I6,/,
     +       '            DE NIVEAU       (NITAES) :',I6,/,
     +       '            DE TYPE         (NTYP)   :',I6)
  101 FORMAT(' %% ERREUR CTYTAE : LES TABLEAUX ELEMENTAIRES NE SONT',
     +' PAS TOUS DU MEME TYPE ( ',I5,' )',/)
   56 FORMAT(1X,78('&')/' FIN DU MODULE CTYTAE '/1X,78('&')/)
C
      IMPRIM = IINFO('I')
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,50) (NX(I),I=1,20)
C
C     INITIALISATIONS ET RECUPERATION DE LA S.D.E TAE
C     COPIE DE LA S.D.E TAE EN S.D.S TAE SI NIVEAUX DIFFERENTS
C
      IF ( NITAE .EQ. NITAES ) THEN
         WRITE (IMPRIM,81)
         STOP
      END IF
C
      IF ( NFTAE .EQ. 0 ) THEN
         WRITE (IMPRIM,55)
         STOP
      END IF
C
      CALL SDREST(M,'TAE ',NFTAE,NITAE,NZTAE,22,NCTAE,ICTAE)
      NE     = M(IATAE2)
      NTACE  = M(IATAE2+2)
      L      = M(IATAE4)
      NTYE   = M(IATAE4+1)
      IF ( NTACE .NE. 1 ) THEN
         NTYS = NTACE - 1
         DO 1 I=1,NTYS
            L = MAX(L,M(IATAE4+4*I))
            IF ( NTYE .NE. M(IATAE4+4*I+1) ) THEN
               WRITE (IMPRIM,101) NTYE
               STOP
            END IF
    1    CONTINUE
      END IF
      NTYS = 5
      IF ( NTYE .EQ. 5 ) NTYS = 2
      IA4 = IATAE4
      IA6 = IATAE6
      IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,103) NFTAE,NITAE,NTYE,
     +                                       NFTAES,NITAES,NTYS
      CALL COPISD(M,'TAE ',6,NITAE,NCTAE,ICTAE,NITAES,NCTAES,ICTAES)
      CALL INICSD(M,'TAE ',NITAES,NZTAE,22,NCTAES,ICTAES)
C
      CALL TROUVE(NTYP,'BDIR',IADIR,LDIR,N,M)
      IF ( IADIR .NE. 0 ) THEN
         NTASD=M(IATAE0+31)
         NAME=ICHAR4('BDIR')
         IF ( NTYS .EQ. 2 ) THEN
            LONG2 = LDIR / 2
            LVAR  = LONG2
         ELSE
            LONG2 = LDIR * 2
            LVAR  = LDIR
         END IF
         DO 2 J=1,NTASD
            IF ( NAME .EQ. M( IATAE1+22*(J-1) ) ) THEN
               CALL READRE(NTYS,'BDI2',IABDI2,LONG2,M,NRET)
               M(IATAE1+22*(J-1)+1) = IABDI2
               M(IATAE1+22*(J-1)+2) = LONG2
               M(IATAE1+22*(J-1)+3) = NTYS
               IF ( NTYS .EQ. 2 ) THEN
                  DO 21 I=1,LVAR
                     JEQUI(1) = M( IADIR + 2*I-2 )
                     JEQUI(2) = M( IADIR + 2*I-1 )
                     XEQUI = DEQUI
                     M( IABDI2+I-1 ) = IEQUI
   21             CONTINUE
               ELSE
                  DO 22 I=1,LVAR
                     IEQUI = M( IADIR+I-1 )
                     DEQUI = XEQUI
                     M( IABDI2+2*I-2 ) = JEQUI(1)
                     M( IABDI2+2*I-1 ) = JEQUI(2)
   22             CONTINUE
               END IF
               CALL TUER('BDIR',M)
               CALL RENOMM('BDI2','BDIR',IABDI2,LONG2,M)
            END IF
    2    CONTINUE
      ENDIF
C
C    MISE A JOUR DU TABLEAU TAE4 DE LA S.D.S.
C    ADRESSAGE DE TAE6 DE LA SDS
C
      L = 2 * L
      IF ( NTYS .EQ. 2 ) L = L / 4
      ICNTR = M(IATAE2+15)
      IF(ICNTR.NE.0.AND.NTYS.EQ.2) L = MAX0(L,M(IATAE4+4*(ICNTR-1)))
      LTAE6 = MAX(LTAE6-2,L) + 2
      CALL READRE(NTYS,CHAR4(NTAE6),IATAE6,LTAE6,M,LE)
      DO 4 I=1,NTACE
         L1 = M(IA4+4*I-4)*2
         IF ( NTYS .NE. 2 ) GO TO 3
         L1 = L1 / 4
         IF ( I .EQ. ICNTR ) L1 = M(IATAE4+4*I-4)
    3    M(IATAE4+4*I-4) = L1
         M(IATAE4+4*I-3) = NTYS
    4 CONTINUE
      CALL SDSAUV(M,'TAE ',NFTAES,NITAES,NZTAE,22,NCTAES,ICTAES,
     +                    NMETAE)
C
      CALL CTYTA1(NE,NTACE,M(IATAE4),M(IATAE5),NTYE,NFTAE,
     +            M(IA6),M(IA6+1),M(IA6+2),M(IA6+2),NTYS,NFTAES,
     +            M(IATAE6),M(IATAE6+1),M(IATAE6+2),M(IATAE6+2),ICNTR)
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,56)
      END
