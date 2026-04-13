      SUBROUTINE TSTCOM
C   
C***********************************************************************
C     BUT : IMPRESSION DU CONTENU DES ZONES COMMUNES
C           POUR LE LOGICIEL GYPTIS VERSION 2.1
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JANVIER 1991                 :
C-----------------------------------------------------------------------
C
      DOUBLE PRECISION ECNVPA,EPS,OMEGA,OMEGA1,OMEGA2,ROMEGA,SUM,SUP,S1
      LOGICAL          FORIMP,NCINT1(2),NILOG1
      REAL             VTG
      COMMON /CTFPAR/  NIPAR1(15)
      COMMON /CTFLOG/  NILOG1(15)
      COMMON /CTFMMG/  NIMMG1(4),SUP,FORIMP,NIMMG2(4)
      COMMON /CTFRES/  NIRES1(8),OMEGA,OMEGA1,OMEGA2,SUM,EPS,ROMEGA,
     .                 NIRES2
      COMMON /CTFROT/  ITFR,EPSFR,VALEPS(8)
      COMMON /CTFINT/  NIINT1(4),S1,NIINT2(5)
      COMMON /CTFEVO/  NIEVO1(10)
      EQUIVALENCE      (NCINT1(1),S1),(NIPAR1(12),VTG),(FORIMP,IFORMP),
     .                 (NIRES1(7),ECNVPA)
C
      IW = IINFO ('I')
      WRITE (IW,'(////29X,10(1H*),''  IMPRESSION DES ZONES COMMUNES'')')
C
C - - COMMUN CTFPAR
C
      WRITE (IW,'(//10X,''COMMUN /CTFPAR/ :''//16X,''NTDL       NOE    -
     .   NE        NB     NBZCS''/10X,5I10)')
     .                   (NIPAR1(I),I= 1, 5)
      WRITE (IW,'(/16X,''NBZC      NBZF      NBNC      NBNF      NEFR''/
     .10X,5I10)')        (NIPAR1(I),I= 6,10)
      WRITE (IW,'(/16X,''NBNS       VTG    NOPTIO   LIBRE 1    NIVEAU''/
     .10X,I10,E10.2,3I10)')  NIPAR1(11),VTG,(NIPAR1(I),I=13,15)
C
C - - COMMUN CTFLOG
C
      WRITE (IW,'(//10X,''COMMUN /CTFLOG/ :''//16X,''PROF    AXISYM    -
     .CDUNS    CDUNIL    CDFROT''/10X,5L10)')
     .                   (NILOG1(I),I= 1, 5)
      WRITE (IW,'(/14X, ''ACTGFR    MIXBLR    CONDNS     GSSUR     LEMKE
     .''/10X,5L10)')      (NILOG1(I),I= 6,10)
      WRITE (IW,'(/14X, ''AITKEN    SERVAR   LIBRE 1   LIBRE 2    CLIMNN
     .''/10X,5L10)')      (NILOG1(I),I=11,15)
C
C - - COMMUN CTFMMG
C
      IF (NIMMG2(4).NE.-1)  THEN
         WRITE (IW,'(//10X,''COMMUN /CTFMMG/ :''//14X,''NIVGRI    NBGRIL
     .    ITPLUS       SUP   LIBRE 1''/10X,3I10,D10.2,I10)')
     .                   (NIMMG1(I),I= 2, 4),SUP,IFORMP
         WRITE (IW,'(/15X,''NBRFX     NBRFY     NTYPE      NBFR''/10X,4I
     .10)')              (NIMMG2(I),I= 1,4)
      ELSE
         WRITE (IW,'(//10X,''COMMUN /CTFMMG/ :''//14X,''NIVGRI    NBGRIL
     .    ITPLUS       SUP    FORIMP''/10X,3I10,D10.2,L10)')
     .                   (NIMMG1(I),I= 1, 3),SUP,FORIMP
         WRITE (IW,'(/15X,''NBRFX     NBRFY     NTYPE    NBDELI''/10X,4I
     .10)')              (NIMMG2(I),I= 1,4)
      END IF
C
C - - COMMUN CTFRES
C
      IF (NIRES2.NE.-1)  THEN
         WRITE (IW,'(//10X,''COMMUN /CTFRES/ :''//14X,''ITERAT    IREACT
     .    ITERAI    MAXITR    MINITR       ISR    NBIRON''/10X,7I10)')
     .                   (NIRES1(I),I= 2, 8)
         WRITE (IW,'(/15X,''OMEGA    OMEGA1    OMEGA2       SUM       EP
     .S    ROMEGA     ETAGE''/10X,6D10.2,I10)')
     .                    OMEGA,OMEGA1,OMEGA2,SUM,EPS,ROMEGA,NIRES2
      ELSE
         WRITE (IW,'(//10X,''COMMUN /CTFRES/ :''//14X,''ITERAT    IREACT
     .    ITERAI    MAXITR    MINITR    ECNVPA''/10X,5I10,D10.2)')
     .                   (NIRES1(I),I= 2, 6),ECNVPA
         WRITE (IW,'(/15X,''AMULT    AMULT1    AMULT2       SUM       EP
     .S    EPSILN     ETAGE''/10X,6D10.2,I10)')
     .                    OMEGA,OMEGA1,OMEGA2,SUM,EPS,ROMEGA,NIRES2
      END IF
C
C - - COMMUN CTFROT
C
      WRITE (IW,'(//10X,''COMMUN /CTFROT/ :''//16X,''ITFR     EPSFR VALE
     .PS(1) VALEPS(2) VALEPS(3)''/10X,I10,4E10.2)')
     .                    ITFR,EPSFR,(VALEPS(I),I= 1, 3)
      WRITE (IW,'(/11X,''VALEPS(4) VALEPS(5) VALEPS(6) VALEPS(7) VALEPS(
     .8)''/10X,5E10.2)') (VALEPS(I),I= 4, 8)
C
C - - COMMUN CTFINT
C
      WRITE (IW,'(//10X,''COMMUN /CTFINT/ :''/)')
      IF (NIINT2(5).EQ.-1)  THEN
         WRITE (IW,'(/16X,''NMAT    NLIGA1    NBELA1        S1''/10X,3I1
     .0,D10.2)')            (NIINT1(I),I= 2, 4),S1
         WRITE (IW,'(/13X,''LIBRE 1   LIBRE 2   LIBRE 3   LIBRE 4   LIBR
     .E 5''/10X,5I10)')     (NIINT2(I),I= 1, 5)
      ELSE
         NON = 0
         WRITE (IW,'(/16X,''NMAT      NDSR   LIBRE 1   LIBRE 2    CHFRON
     .''/10X,3I10,2L10)')   (NIINT1(I),I= 2, 4),NON,NCINT1(2)
         WRITE (IW,'(/16X,''NBGRM     NBNDZ    NBFRON    NBCLRF    NBNDB
     .L''/10X,5I10)')       (NIINT2(I),I= 1, 5)
      END IF
C
C - - COMMUN CTFEVO
C
      WRITE (IW,'(//10X,''COMMUN /CTFEVO/ :''//16X,''ITER    ITEMAX   LI
     .BRE 1   LIBRE 2   LIBRE 3''/10X,6I10)')
     .                      (NIEVO1(I),I= 1, 5)
      WRITE (IW,'(/13X,''LIBRE 4   LIBRE 5   LIBRE 6   LIBRE 7   LIBRE 8
     .''/10X,5I10)')        (NIEVO1(I),I= 6,10)
C
      WRITE (IW,'(//10X,''FIN DE DESCRIPTION TSTCOM '',41(1H*)//)')
C
      END
