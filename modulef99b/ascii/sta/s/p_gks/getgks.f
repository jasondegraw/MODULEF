      subroutine getgks(x,y,string,mouse,n)
      real x,y
      character*1,string,mouse
      integer n
      INTEGER TYPE(2)
      INTEGER LCDNR,MLDR,ERRIND,MODE,ESW,TNR
      INTEGER PET
       REAL EAREA(4),IPX,IPY
        INTEGER LDR
        CHARACTER*80 DATREC(1)
      CHARACTER*256 BUF
 
 
      MLDR=1
      LCDNR=1
      TYPE(1)=0
      CALL GQLCS(1,LCDNR,TYPE,MLDR,ERRIND,MODE,ESW,
     *TNR,IPX,IPY,PET,EAREA,LDR,DATREC(MLDR))
       CALL GINLC(1,1,1,0.,0.,2,0.,4095.,0.,4095.,LDR,DATREC)
       CALL GRQLC(1,1,ISTAT,ITNR,X,Y)
       INIPOS=1
       BUF(1:1)='>'
C       PRINT*,'ENTRER LA VALEUR DE INIPOS'
C       READ(*,*)INIPOS
      CALL GINST(1,1,1,BUF,1,0.,4095.,0.,4095.,1,INIPOS
     $             ,LDR,DATREC)
       CALL GRQST(1,1,ISTAT,INBC,STRING)
       end
