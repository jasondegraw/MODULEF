      subroutine zgcomp(gener,sizgen,mem,rmem,dmem,sizmem,etiq,carte)
      integer etiq,sizgen,sizmem
      character*131 carte
      include 'zgcommon.ins'

      integer gener(sizgen),mem(sizmem)
      real    rmem(sizmem)
      double precision dmem(sizmem/2)

      external zgscan,zganal,zg
      integer zgscan,zganal,zg

      integer sizpil
      parameter(sizpil=111)
      integer pile(sizpil),ppile,debutg,i
      save ppile,pile

      if(etiq.ne.0)then
        debutg=1
        ppile=1
        pile(1)=1
      endif   
      nuetiq=etiq
      if(ppile.gt.0)then
c       on passe aussi les tableaux de generation en parametres
        i=zganal(pile,debutg,zg,sizpil,ppile,zgscan
     &  ,gener,sizgen,mem,rmem,dmem,sizmem,carte)
      endif
      end
