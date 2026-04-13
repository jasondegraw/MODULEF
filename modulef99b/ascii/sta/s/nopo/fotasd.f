      SUBROUTINE FOTASD(M,NIVEAU,NTASD,NTAB1,IATAB1,LTAB1)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  FOTASD :  CREER LE TABLEAU DES COURBES ASSOCIE A UNE SD NOPO
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C  -------------------
C  M       : LE SUPER TABLEAU
C  NFIC    : FICHIER CONTENANT LES COURBES ( COMMON )
C  NTASD   : NOMBRE TOTAL DE TABLEAU ASSOCIE ( OUT )
C  TAB1    : TABLEAU DES CARACTERISTIQUES DES TABLEAUX ASSOCIES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL GEORGE 1986
C  ...................................................................
      CHARACTER*4 CHAR4,NAME,NAMES,BUFF,EQUATI*72,NTEST
      DIMENSION M(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NX(28),LONREE,IMPRE,IFILL(3)
      COMMON/COMCOU/NCOU,IACOU,LCOU,NFIC,NBENR,LONCOU
C
      REWIND (NFIC)
C     ADRESSAGE D'UN TABLEAU SUR UNE ZONE TAMPON
      NAME = 'CFXX'
      NTY =  4
      L   = LONCOU + 1
      CALL READRE(NTY,NAME,IA,L,M,IRET)
      NAMES = NAME
      IAUX  = IA
      IAUX  = IAUX + 1
      LS    = 0
      J     = 0
      NBRCOU = 0
      NBREC  = 0
    1 CONTINUE
C        LECTURE DES ENREGISTREMENT ( J=1,NBENR)
         J = J + 1
         IF ( J .GT. NBENR ) GO TO 6
         READ (NFIC) LONG,(M(IAUX+I),I=1,LONG)
C        NOMBRE D'ENREGISTREMENT POUR LA COURBE LUE
         NBREC = NBREC + 1
         WRITE ( BUFF,'(I4)') LONG
         M(IAUX) = ICHAR4(BUFF)
         WRITE (EQUATI,'(18A4)') (M(IAUX+I), I=1,LONG)
         IAUX = IAUX + LONG + 1
         LS = LS + LONG + 1
C        RECHERCHE DU NUMERO DE LA COURBE NBRCOU + 1
         IF ( INDEX(EQUATI,'=') .NE. 0 ) THEN
            NUMERO = 0
            DO 2 K=1,INDEX(EQUATI,'(') - 1
               KK = INDEX('0123456789',EQUATI(K:K))
               IF ( KK .EQ. 0 ) GO TO 2
               NUMERO = NUMERO * 10 + KK - 1
    2       CONTINUE
         END IF
         IF ( INDEX(EQUATI,';') .NE. 0 ) THEN
C            LA COURBE EST LUE ENTIEREMENT
             WRITE ( BUFF,'(I4)') NBREC
             M(IA) = ICHAR4(BUFF)
             LS   = LS + 1
             IPOS = 3
             JCAR = NUMERO / 10
             NAME = 'CFXX'
             NAMI = INCANO(NAME,JCAR,IPOS)
             IPOS = 4
             JCAR = NUMERO -  10 * ( NUMERO / 10 )
             NAME = CHAR4(NAMI)
             NAMI = INCANO(NAME,JCAR,IPOS)
             NAME = CHAR4(NAMI)
C            MISE A JOUR DU TABLEAU DESCRIPTEUR ( NOP1 )
C            TEST : LA COURBE EST NOUVELLE ?
             NTAOLD = LTAB1 / 22
             IF ( NTAOLD .NE. 0 ) THEN
                DO 3 K=1,NTAOLD
                   NTEST = CHAR4( M(IATAB1 + 22 * (K-1) ) )
                   IF ( NTEST .EQ. NAME ) THEN
                      LS    =  0
                      IAUX  = IA + 1
                      NBREC = 0
                      GO TO 1
                   END IF
    3           CONTINUE
             END IF
             LTAB11 = LTAB1 + 22
             CALL READRE(1,CHAR4(NTAB1),IATA11,LTAB11,M,NS)
             IF ( LTAB1 .NE. 0 ) THEN
                IF ( IATA11 .NE. IATAB1 ) THEN
                   CALL TRTATA(M(IATAB1),M(IATA11),LTAB1)
                   IATAB1 = IATA11
                END IF
             ELSE
                IATAB1 = IATA11
             END IF
             LTAB1 = LTAB11
C            NOUVELLE COURBE
             NBRCOU = NBRCOU + 1
             NBREC  = 0
             IAT = IATAB1 - 1 + LTAB1 - 22
             CALL READRE(NTY,NAME,IAS,LS,M,IRET)
             CALL TRTATA(M(IA),M(IAS),LS)
             NAMI = ICHAR4(NAME)
             M(IAT+1) = NAMI
             M(IAT+2) = IAS
             M(IAT+3) = LS
             M(IAT+4) = NTY
             LS     = 0
C            COMMENTAIRES
             DO 4 K=1,18
                M(IAT+4+K) = ICHAR4('    ')
    4        CONTINUE
             M(IAT+5) = ICHAR4('COUR')
             M(IAT+6) = ICHAR4('BE A')
             M(IAT+7) = ICHAR4('SSOC')
             M(IAT+8) = ICHAR4('IEE ')
             M(IAT+9) = ICHAR4(':   ')
             WRITE (BUFF,'(I4)') NUMERO
             M(IAT+10) = ICHAR4(BUFF)
             IAUX = IA + 1
         END IF
      GO TO 1
    6 CONTINUE
      NTASD = NBRCOU
      CALL TUER('CFXX',M)
      END
