      SUBROUTINE INIMSQ(NUFEG)
C ======================================================================
C BUT : INITIALISE LE MASQUE ET LA FENETRE NUFEG POUR LE TRACE
C ======================================================================
C ENTREE :
C      NUFEG : NUMERO DE LA FENETRE
C ======================================================================
C PROGRAMMEUR : ARDESHIR GOLGOLAB INRIA AVRIL 1988
C ======================================================================
C
C ======================================================================
C === INCLUDE DES VARIABLES ET DES COMMONS DE L'INTERACTIF
C ======================================================================
      PARAMETER(MAXFEN=4,MAXMEN=60,MAXITE=25,MAXGME=150)
      INTEGER NBFEIN
      REAL XMINFE(MAXFEN),XMAXFE(MAXFEN),YMINFE(MAXFEN),YMAXFE(MAXFEN)
      REAL HAUTXT(MAXFEN)
      INTEGER NBRMEN(MAXFEN)
      CHARACTER*20 NOMMEN(MAXFEN,MAXMEN)
      INTEGER NUMMEN(MAXFEN,MAXMEN)
      INTEGER ITEMEN(MAXGME)
      CHARACTER*20 EXPITE(MAXGME,MAXITE)
      CHARACTER*20 ITEHLP(MAXGME,MAXITE)
      INTEGER NIVARB(MAXFEN)
      CHARACTER*20 ARBRE(MAXFEN,MAXITE)
      INTEGER NIVTXT(MAXFEN),MENAFF(MAXFEN)
      COMMON/INTNUM/NBFEIN,XMINFE,XMAXFE,YMINFE,YMAXFE,NUMMEN,ITEMEN,
     +              NIVARB,NBRMEN,HAUTXT,NIVTXT,MENAFF
      COMMON/INTCAR/NOMMEN,EXPITE,ARBRE
      COMMON/INTHLP/ITEHLP
C
      PARAMETER ( MAXFEG=100 , SEPAR=2.5)
      INTEGER NBFEGR
      REAL XMINFG(MAXFEG),XMAXFG(MAXFEG),YMINFG(MAXFEG),YMAXFG(MAXFEG)
      REAL XMINMG(MAXFEG),XMAXMG(MAXFEG),YMINMG(MAXFEG),YMAXMG(MAXFEG)
      COMMON/INTGRA/NBFEGR,XMINFG,XMAXFG,YMINFG,YMAXFG,
     +                     XMINMG,XMAXMG,YMINMG,YMAXMG
      COMMON/INPGRA/ HAUTXG(MAXFEG),XTEXTG(MAXFEG),YTEXTG(MAXFEG)
      LOGICAL ACTFEN(MAXFEN),ACTGRA(MAXFEG),ACTITE(MAXFEN,MAXITE)
      COMMON/INTLOG/ACTFEN,ACTGRA,ACTITE,VIDE(100)
C ======================================================================
      REAL X(4),Y(4),XM(4),YM(4)
C
      X(1) = XMINFG(NUFEG)
      X(2) = XMAXFG(NUFEG)
      X(3) = X(2)
      X(4) = X(1)
      Y(1) = YMINFG(NUFEG)
      Y(2) = Y(1)
      Y(3) = YMAXFG(NUFEG)
      Y(4) = Y(3)
C
      XM(1) = XMINMG(NUFEG)
      XM(2) = XMAXMG(NUFEG)
      XM(3) = XM(2)
      XM(4) = XM(1)
      YM(1) = YMINMG(NUFEG)
      YM(2) = YM(1)
      YM(3) = YMAXMG(NUFEG)
      YM(4) = YM(3)
C
      CALL MASQU2( XM(1),XM(2),YM(1),YM(3) )
      CALL FENTR2( X(1),X(2),Y(1),Y(3) )
C
      END
