// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

model WarpScatterIntegers "Record indexing and counter prefix arithmetic for deterministic scatter"
  function recordIndex
    input Integer worker;
    output Integer index;
  algorithm
    index := worker;
  end recordIndex;

  function sameDestination
    input Integer left, right;
    output Boolean same;
  algorithm
    same := left == right;
  end sameDestination;

  function addCounters
    input Integer left(min = -2147483648, max = 2147483647);
    input Integer right(min = -2147483648, max = 2147483647);
    output Integer value;
  algorithm
    value := left + right;
  end addCounters;

  function subtractCounters
    input Integer inclusive(min = -2147483648, max = 2147483647);
    input Integer value(min = -2147483648, max = 2147483647);
    output Integer exclusive;
  algorithm
    exclusive := inclusive - value;
  end subtractCounters;

  function counterInBounds
    input Integer destination, size;
    output Boolean valid;
  algorithm
    valid := destination >= 0 and destination < size;
  end counterInBounds;

  function destinationFromKey
    input Integer key;
    output Integer destination;
  protected
    constant Integer radix = 4294967296;
  algorithm
    destination := div(key - mod(key, radix), radix);
  end destinationFromKey;

  function linearThread
    input Integer blockIndex, width, threadIndex;
    output Integer index;
  algorithm
    index := blockIndex*width + threadIndex;
  end linearThread;

  function stridedOffset
    input Integer index, stride;
    output Integer offset;
  algorithm
    offset := index*stride;
  end stridedOffset;

  function before
    input Integer left, right;
    output Boolean earlier;
  algorithm
    earlier := left < right;
  end before;

  function isNegative
    input Integer value;
    output Boolean negative;
  algorithm
    negative := value < 0;
  end isNegative;

  function counterReplay
    input Integer keys[:], values[size(keys, 1)], order[size(keys, 1)], bases[:];
    output Integer prefixesAndTotals[size(keys, 1) + size(bases, 1)];
  protected
    Integer source, destination, previous, total;
  algorithm
    prefixesAndTotals := cat(1, fill(-1, size(keys, 1)), bases);
    previous := -1;
    total := 0;
    for row in 1:size(keys, 1) loop
      source := order[row];
      destination := destinationFromKey(keys[source]);
      if not isNegative(destination) then
        if not sameDestination(previous, destination) then
          total := if counterInBounds(destination, size(bases, 1)) then bases[destination + 1] else 0;
        end if;
        prefixesAndTotals[source] := total;
        total := addCounters(total, values[source]);
        if counterInBounds(destination, size(bases, 1)) then
          prefixesAndTotals[size(keys, 1) + destination + 1] := total;
        end if;
      end if;
      previous := destination;
    end for;
  end counterReplay;

  final parameter Integer recordCount = 16;
  final parameter Integer counterCount = 9;
  input Integer worker = 0;
  input Integer key = 0;
  input Integer leftDestination = 0, rightDestination = 0, leftValue = 0, rightValue = 0;
  input Integer blockIndex = 0, blockWidth = 256;
  input Integer stride = 1;
  input Integer keys[recordCount] = fill(0, recordCount), values[recordCount] = fill(0, recordCount);
  input Integer order[recordCount] = 1:recordCount, bases[counterCount] = fill(0, counterCount);
  output Integer index(start = 0);
  output Boolean same(start = false);
  output Integer total(start = 0);
  output Integer exclusive(start = 0);
  output Boolean valid(start = false);
  output Integer destination(start = 0);
  output Integer tid(start = 0);
  output Integer offset(start = 0);
  output Boolean earlier(start = false), negative(start = false);
  output Integer prefixesAndTotals[recordCount + counterCount](each start = 0);
protected
  Clock tick = Clock(1, 200);
equation
  when tick then
    index = recordIndex(sample(worker));
    same = sameDestination(sample(leftDestination), sample(rightDestination));
    total = addCounters(sample(leftValue), sample(rightValue));
    exclusive = subtractCounters(sample(leftValue), sample(rightValue));
    valid = counterInBounds(sample(leftDestination), sample(rightDestination));
    destination = destinationFromKey(sample(key));
    tid = linearThread(sample(blockIndex), sample(blockWidth), sample(worker));
    offset = stridedOffset(sample(worker), sample(stride));
    earlier = before(sample(leftValue), sample(rightValue));
    negative = isNegative(sample(leftValue));
    prefixesAndTotals = counterReplay(sample(keys), sample(values), sample(order), sample(bases));
  end when;
end WarpScatterIntegers;
