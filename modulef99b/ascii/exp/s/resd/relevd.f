      SUBROUTINE RELEVD(M,DM,NTY,NFBI,NIBI,IAGEN,IAADR,IANFRO,IAFRON,
     +                 IACOEF,ICMUA,ICAMAT,NOBS,JJBS,ICB,NDSD,NFB,NIB)
      PARAMETER (EPS =1.E-06,NITMAX=600,NBORT=80)
      CHARACTER*4 CHAR4
      CHARACTER*72 NOBS
      DOUBLE PRECISION DM ,ZERO
      DIMENSION NFB(NDSD),NIB(NDSD),
     &          ICMUA(NDSD),ICB(NDSD),ICAMAT(NDSD),
     &          DM(*),M(*)
      DIMENSION NZB(16)
      VTG  = 1.E+16
C      IMPRE  = 0    OPTIM
C      UN   = 1.    OPTIM
C      ZERO = 0.   OPTIM
      CALL TYPMOT(NTY,NBREMO)
      NTY    = M(IAGEN+3)
      NDSD   = M(IAGEN)
C      NDIM   = M(IAGEN+4)   OPTIM
      ND     = M(IAGEN+5)
         CALL SDREST(M,'B   ',NFBI,NIBI,NZB,16,N1,ICBI)
         IABI2 = M(ICBI+8)
C         IABI4 = M(ICBI+14)    OPTIM
C         NTDLB = M(IABI2+3)   OPTIM
         NBTAB = M(IABI2+7)
C
C
C ***** LES TABLEAUX DE TRAVAIL ******
C
C     TABLEAUX LOCAUX PAR SOUS-DOMAINE
C     --------------------------------
      NDGLO  = M(IAADR+NDSD)
      CALL READRE(NTY,':Z',IAZ,NDGLO*NBREMO*NBTAB,M,N)
C      LFRON = M(IAGEN+2)     OPTIM
C
C     TABLEAUX GLOBAUX
C     ----------------
      IGLOB  = M(IAGEN+1)
C      IGLOBD = IGLOB*NBREMO    OPTIM
      CALL READRE(NTY,':WG',IAWG,IGLOB*NBREMO,M,N)
C
      DO 21 IG = 1,NBTAB
        IF(NFBI .GT. 0) READ(NFBI) LE,(M(IAWG+I-1),I=1,LE)
         IF (LE.NE.(IGLOB*NBREMO)) THEN
         PRINT*,'ERR RELEV : LONGUEUR DE B4<>IGLOB'
         STOP
        ENDIF
        DO 6 NDS = 1,NDSD
           IAMUA4 = M(ICMUA(NDS)+14)
           IAMUA5 = M(ICMUA(NDS)+17)
           IFR    = M(IANFRO+NDS-1) * NBREMO
           IFRO   = IAFRON+2*M(IANFRO+NDS-1)
           NOEFI  = M(IANFRO+NDS) - M(IANFRO+NDS-1)
C           IFROG  = IFRO+NOEFI   OPTIM
           LTAB   = M(IAADR+NDS)-M(IAADR+NDS-1)
           IADE   = NBREMO*(NBTAB*M(IAADR+NDS-1)+LTAB*(IG-1))
           NTDL   = M(IAADR+NDS)-M(IAADR+NDS-1)
           ICOND  = 1 
           ZERO   = 0.
           CALL DSCAL(NTDL,ZERO,M(IAZ+IADE),1)
           CALL LIMID(ICOND,NTDL,M(IAZ+IADE),IGLOB,M(IAWG),
     &              NOEFI,M(IFRO),M(IACOEF+IFR),VTG)
           CALL DRCH1D(M(IAMUA4),M(IAMUA5),M(IAZ+IADE),NTDL,1,2,
     &                 M(IAZ+IADE))
  6      CONTINUE
  21  CONTINUE
C
       DO 10 NDS = 1,NDSD
C
C   CREATION DE LA SD B OU EST STOKEE LA SOLUTION
C
         NIB(NDS) = NDS
         NTBASD = 1
         CALL INICSD(M,'B   ',NIB(NDS),NZB,16,NCBS,ICB(NDS))
         CALL SAUCSD(M,'B   ',NIB(NDS),NZB,16,NCBS,ICB(NDS))
         LB0        = 32
         NB0        = NZB(2)
         CALL READRE(1,CHAR4(NB0),IAB0,LB0,M,I)
         M(ICB(NDS)+2) = IAB0
         M(ICB(NDS)+3) = LB0
         CALL INTAB0('B   ',NIB(NDS),NTBASD,M(IAB0))
C
C TABLRAU B1
C
         M(ICB(NDS)+4) = M(ICBI+4)
         M(ICB(NDS)+5) = M(ICBI+5)
         M(ICB(NDS)+6) = M(ICBI+6)
C
C TABLEAU B2
C
         LB2       = 11
         NB2       = M(ICB(NDS)+7)
         CALL READRE(1,CHAR4(NB2),IAB2,LB2,M,N)
         M(ICB(NDS)+8) = IAB2
         M(ICB(NDS)+9) = LB2
         M(IAB2)   = NTY
         M(IAB2+1) = 1
         M(IAB2+2) = 1
         LTAB      = M(IAADR+NDS)-M(IAADR+NDS-1)
         M(IAB2+3) = LTAB
         M(IAB2+4) = 1
         M(IAB2+5) = 1
         M(IAB2+6) = M(M(ICMUA(NDS)+8)+9)
         M(IAB2+7) = NBTAB
         M(IAB2+8) = ND
         M(IAB2+9) = LTAB
         M(IAB2+10) = -1
C
C TABLEAU B3
C
         NB3       = M(ICBI+10)
         LB3       = M(ICBI+12)
         CALL READRE(1,CHAR4(NB3),IAB3,LB3,M,N)
         M(ICB(NDS)+10)  = NB3
         M(ICB(NDS)+11)  = IAB3
         M(ICB(NDS)+12)  = LB3
         M(IAB3)         = 0
         M(IAB3+1)       = LTAB
C
C TABLEAU B4
C
         IAB4  = IAZ +NBREMO*M(IAADR+NDS-1)*NBTAB
         LB4   = NBREMO*LTAB
         M(ICB(NDS)+14) = IAB4
         M(ICB(NDS)+15) = LB4
C
C SAUVERGARDE SUR FICHIER
C
         WRITE(NOBS(JJBS:JJBS+4),'(A,I4.4)') '.',NDS
         CALL TRUNIT (NFB(NDS))
         CALL OUVRIS(NFB(NDS),NOBS,'UNFORMATTED',0)
C
         CALL SDSAUV(M,'B   ',NFB(NDS),NDS,M(ICB(NDS)),16,NCB,
     &                ICB(NDS),IPT)
         IF (NFB(NDS).GT.0) THEN
          DO 22 J = 1,NBTAB
           WRITE(NFB(NDS)) LB4,(M(IAB4+NBREMO*LTAB*(J-1)+I-1),I=1,LB4)
  22      CONTINUE
         ENDIF
         CLOSE(NFB(NDS))
  10   CONTINUE
      END
