      SUBROUTINE TOUCHE (ZONE,DEB,FIN,NNCV,RTVCU,NBGROU,NBNOD,TVCUL,
     .                   NBORD,PAS)
C
C***********************************************************************
C     BUT : IMPRESSION DES DONNEES RELATIVES AU CONTACT POUR UNE ZONE
C           DE CONTACT DETERMINEE.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, MARS 1990                    :
C-----------------------------------------------------------------------
C
      CHARACTER*12     TXT
      LOGICAL          CDUNS
      INTEGER          DEB,FIN,NBGROU(NBZC),NBNOD(NBZC,*),
     .                 NBORD(2,NBZC),NNCV(2,NBNC),ZONE,ZONEVV
      REAL             PAS(NBZC),RTVCU(NBZC),TVCUL(NBZC,*)
      COMMON /CTFPAR/  NTDL,CTFPA1(4),NBZC,CTFPA2,NBNC,CTFPA3(7)
      COMMON /CTFLOG/  CTFLO1(2),CDUNS,CTFLO2(12)
C
      IW = IINFO ('I')
C
C - - TYPE DE LA ZONE DE CONTACT
C
      IF (CDUNS)  THEN
         ZONEVV = ZONE+1
         NREF   = IABS (NNCV(2,FIN+1))
         IF ((ZONE/2)*2 .EQ. ZONE)  THEN
            ZONEVV = ZONE-1
            NREF   = IABS (NNCV(2,DEB-1))
         END IF
         WRITE (IW,'(/18X,''CONTACT DE DEUX SOLIDES DEFORMABLES''/18X,''
     .ZONE VIS A VIS NUMERO'',I4,''  REFERENCE'',I4)')  ZONEVV,NREF
      ELSE
            CALL ECRVCU (ZONE,DEB,FIN,NNCV,RTVCU,NBGROU,NBNOD,TVCUL)
      END IF
C
C - - PAS DU MAILLAGE ET NATURE DES NOEUDS EXTREMES DE LA ZONE
C
      WRITE (IW,'(18X,''PAS DU MAILLAGE '',G15.5)')  PAS(ZONE)
*
      NDD = NNCV(1,DEB)
      TXT = ' DE BORD'
      IF (NBORD(1,ZONE).GT.0)  TXT = ' NON DE BORD'
      WRITE (IW,'(18X,''NOEUDS EXTREMES DE LA ZONE : PREMIER :'',I5,''  
     .NOEUD'',A)')  NDD,TXT
      NDF = NNCV(1,FIN)
      TXT = ' DE BORD'
      IF (NBORD(2,ZONE).GT.0)  TXT = ' NON DE BORD'
      WRITE (IW,'(47X,''DERNIER :'',I5,''  NOEUD'',A)')  NDF,TXT
C
      END
