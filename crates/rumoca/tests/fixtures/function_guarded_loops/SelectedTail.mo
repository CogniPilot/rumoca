function tailSum
  input Real values[:];
  input Integer first;
  output Real value;
protected
  Integer count;
algorithm
  value := 0.0;
  if first <= size(values, 1) then
    count := size(values, 1) - first + 1;
    if count > 0 then
      for k in 1:count loop
        value := value + values[first + k - 1];
      end for;
    end if;
  end if;
end tailSum;

model SelectedTail
  Real a[3] = {2, 3 + time, 4};
  Real active = tailSum(a, 2);
  Real empty = tailSum(a, 4);
end SelectedTail;
