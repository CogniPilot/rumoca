within Rumoca.MathUtilities;
pure function utf8Octets
  input String text;
  output Integer octets[:];
  external "builtin" utf8Octets(text, octets);
end utf8Octets;

function hashString "Hash the octets before the first C string terminator"
  input String text;
  output Integer hash;
protected
  Integer octets[:] = utf8Octets(text);
  Integer n;
algorithm
  n := size(octets, 1);
  for k in 1:size(octets, 1) loop
    if octets[k] == 0 then
      n := k - 1;
      break;
    end if;
  end for;
  hash := hashAP(octets[1:n]);
end hashString;
