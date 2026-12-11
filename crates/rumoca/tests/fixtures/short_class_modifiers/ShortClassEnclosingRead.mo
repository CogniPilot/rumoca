package S
  model Part parameter Real k=1; input Real u=0; Real y=k*u; end Part;
  model A "nested class reads an enclosing constant"
    constant Real c=2; model Inner extends Part(k=c); end Inner; Inner i; end A;
  model B "short class reads an enclosing parameter"
    parameter Real g=5; model Q = Part(k=g); Q q; end B;
  model C "short class reads an enclosing constant"
    constant Real c=2; model Q = Part(k=c); Q q; end C;
  model D "short class reads an enclosing variable"
    Real v=time; model Q = Part(u=v); Q q; end D;
  constant Real pc=7;
  model E "short class reads a package constant" model Q = Part(k=pc); Q q; end E;
  model F "short class reads an enclosing parameter fixed at initialization"
    parameter Real g(fixed=false); model Q = Part(k=g, u=1); Q q;
  initial equation
    g = 3;
  end F;
  model G "short class of a short class reads an enclosing variable"
    Real v=time; model Q0 = Part(u=2*v); model Q = Q0; Q q; end G;
  model W "the reading class is itself a component" D d; end W;
  model H "a final short class modifier reads an enclosing variable"
    Real v=time; model Q = Part(final u=v); Q q; end H;
  model R "a long class extends a short class"
    model Q = Part(k=3, u=1); model L extends Q; end L; L l; end R;
  model Y "an array of a short class reads an enclosing variable"
    Real v=time; model Q = Part(u=v); Q q[2]; end Y;
  model O "the declaration's own modifier precedes the short class's"
    Real v=time; model Q = Part(u=v, k=2); Q q(u=1); end O;
end S;
