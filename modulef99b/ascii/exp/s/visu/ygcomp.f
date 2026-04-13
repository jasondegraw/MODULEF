      subroutine ygcomp(gener,sizgen,mem,rmem,dmem,sizmem,etiq,carte)
      integer etiq,sizgen,sizmem
      character*131 carte
      include 'td2d.ins'
c========================================================
      integer gener(sizgen),mem(sizmem)
      real    rmem(sizmem)
      double precision dmem(sizmem/2)

      external ygscan,yganal,yg,reflxg,scnbut
      integer ygscan
      logical yganal,yg

      integer sizpil
      parameter(sizpil=256)
      integer pile1(sizpil),ppile1,debutg1
      logical result
      save ppile1,pile1

      nuetiq=etiq
      if(etiq.ne.0)then
        debutg1=1
        ppile1=1
        pile1(1)=1
      endif
      if(ppile1.gt.0)then
c       on passe aussi les tableaux de generation en parametres aux analyseurs
        result=yganal(pile1,debutg1,yg,sizpil,ppile1,ygscan,reflxg
     &    ,gener,sizgen,mem,rmem,dmem,sizmem,carte,infile,outfil)
      endif
      end
