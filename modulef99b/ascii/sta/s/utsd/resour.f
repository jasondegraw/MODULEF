      SUBROUTINE RESOUR(NOPT,NOMOD1,NOMOD2,NOMSD,NTSD,MCMSD,MCOSD,
     +                  NFSD,NESD,NMNFSD)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IMPRESSION DES RESSOURCES NECESSAIRES A UN MODULE : SUPPRIME
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 ET IRIA PARIS SEPTEMBRE 1977
C ......................................................................
      CHARACTER*4 NOMOD1,NOMOD2,NOMSD,NTSD
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
    5 FORMAT(/'  ** WARNING RESOUR : CE S.P. EST INOPERANT '/)
      WRITE (IMPRIM,5)
      END
