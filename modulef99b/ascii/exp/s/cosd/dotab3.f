         SUBROUTINE DOTAB3(M,ICODEL,IELECA,NOPOEX)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  DOTAB3 :  CREATION DU TABLEAU MAI3
C  ------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  -------------------
C  M      : SUPER TABLEAU
C  ICODEL : NOMS DES CODES DES ELEMENTS PAR SOUS DOMAINES CF COMACO
C  NOPOEX : = 0 SI DONNEE PAR CARTE , > 0 SI DONNEE PAR SD NOPO
C  IELECA : = 0 SI BIBLI            , > 0 SI DONNEE PAR CARTES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : DANIELE LEROY IRIA 954 90 20
C  ...................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*),ICODEL(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NTX(28),LONREE,IMPRE,IFILL(3)
      COMMON/ALMAIL/NEMAIL,
     +       NMAI0,IAMAI0,LMAI0,NMAI1,IAMAI1,LMAI1,NMAI2,IAMAI2,LMAI2,
     +       NMAI3,IAMAI3,LMAI3,NMAI4,IAMAI4,LMAI4,NMAI5,IAMAI5,LMAI5,
     +       NMAI6,IAMAI6,LMAI6,NMAI7,IAMAI7,LMAI7,NMAI8,IAMAI8,LMAI8,
     +       NMAI9,IAMAI9,LMAI9,NMAIA,IAMAIA,LMAIA,NMAIB,IAMAIB,LMAIB,
     +       NMAIC,IAMAIC,LMAIC,NMAID,IAMAID,LMAID,NMAIE,IAMAIE,LMAIE,
     +       NMAIF,IAMAIF,LMAIF,NMAIG,IAMAIG,LMAIG,NMAIH,IAMAIH,LMAIH,
     +       NMAII,IAMAII,LMAII,NMAIJ,IAMAIJ,LMAIJ,NMAIK,IAMAIK,LMAIK,
     +       NMAIL,IAMAIL,LMAIL
      COMMON/ALNOPO/NENOPO,
     +       NNOP0,IANOP0,LNOP0,NNOP1,IANOP1,LNOP1,NNOP2,IANOP2,LNOP2,
     +       NNOP3,IANOP3,LNOP3,NNOP4,IANOP4,LNOP4,NNOP6,IANOP6,LNOP6
C
C 3-EME TABLEAU - CONSTANTES ENTIERES ASSOCIEES AU MAILLAGE
C ---------------------------------------------------------
      IF ( NOPOEX .NE. 0 ) THEN
         NMMAM = M(IAMAI2+8)
         LMAI3 = MAX(LMAI3,NMMAM)
         CALL READRE(1,CHAR4(NMAI3),IAMAI3,LMAI3,M,NRET)
      END IF
C    MAILLAGE PAR CARTES : LIRE NDSD
      IF ( NOPOEX .EQ. 0 ) THEN
         CALL LECTU4(1,NE,NOE,NP,NDSD)
         LMAI3 = 4 + 32 * NDSD
         M(IAMAI2+8) = LMAI3
         CALL READRE(1,CHAR4(NMAI3),IAMAI3,LMAI3,M,NRET)
                           ELSE
         NE   = M(IANOP2+4)
         NOE  = M(IANOP2+14)
         NP   = M(IANOP2+21)
         NDSD = M(IANOP2+2)
      END IF
      M(IAMAI3)    = NE
      M(IAMAI3+1)  = NOE
      M(IAMAI3+2)  = NP
      M(IAMAI3+3)  = NDSD
C TABLEAUX DES TYPES D ELEMENTS
      IAM  = IAMAI3+3
      LND  = NDSD*32
      DO 37 JND=1,LND
         M(IAM+JND)=ICHAR4('    ')
   37 CONTINUE
      NTYELM = M(IAMAI2+2)
      DO 40 JNT=1,NTYELM
         JJ = JNT - 1
         NCGE  = M(IAMAIC+JJ)
         NCGE1 = MIN(NCGE,8)
         NOM2  = M(IAMAIB+4*JJ+1)
         NOM3  = M(IAMAIB+4*JJ+2)
         J2   = 0
         NTYP = 0
            DO 52 IVER=1,NDSD
               DO 52 IV1=1,2
                  J2 = J2 + NTYP + 1
                  NTYP = 2 * ICODEL(J2)
                  IF ( NTYP .EQ. 0 ) GO TO 52
                  NTY = NTYP + J2 - 1
                  DO 51 IV=J2,NTY,2
                     IF (ICODEL(IV+1).NE.NOM2 .OR. ICODEL(IV+2).NE.NOM3)
     +               GOTO 51
                     IF ( IV1 .EQ. 1 ) GO TO 41
                     GO TO 42
   51             CONTINUE
                  GO TO 52
   41             I = 2*NCGE1 - 1
                  M(IAM+(2*(I-1)+1+32*(IVER-1))) = NOM2
                  M(IAM+(2*I+32*(IVER-1)))       = NOM3
                  GO TO 52
   42             I = 2*NCGE1
                  M(IAM+(2*(I-1)+1+32*(IVER-1))) = NOM2
                  M(IAM+(2*I+32*(IVER-1)))       = NOM3
   52       CONTINUE
   40 CONTINUE
C
C     REEXPLORATION DE MAI3 POUR MISE A JOUR
C     -------------------------------------
      IAM = IAMAI3 + 4
      DO 55 JND=1,NDSD
         DO 54 K=1,8
            NOM1 = M( IAM+4*(K-1))
            IF ( CHAR4(NOM1) .EQ. '    ' ) THEN
               NOM2 = M( IAM +4*(K-1)+2)
               IF ( CHAR4(NOM2) .NE. '    ' ) THEN
                   M( IAM + 4*(K-1)     ) = M( IAM + 4*(K-1) + 2 )
                   M( IAM + 4*(K-1) + 1 ) = M( IAM + 4*(K-1) + 3 )
               END IF
            END IF
   54    CONTINUE
         IAM  = IAM + 32
   55 CONTINUE
      END
