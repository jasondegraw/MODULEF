      subroutine erda2(ikey,buf,n,ires)
      integer ikey(4),n,ires,iadr
      real buf(n)
c
c     ecrit n real de ikey (32 bits)
c
      call gstda2(6,ikey,n,iadr,buf,ires)
      end
