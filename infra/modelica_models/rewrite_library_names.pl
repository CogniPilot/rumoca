#!/usr/bin/env perl
# Rewrite the imported modelica_models sources for their new roots
# (SPEC_0055 NUM-002..NUM-005). Mechanical and idempotent: run once on the
# files under modelica/Numerics and modelica/Robotics; the commit that runs it
# contains nothing else.
#
#   perl infra/modelica_models/rewrite_library_names.pl $(git ls-files 'modelica/Numerics/*' 'modelica/Robotics/*' | grep -E '\.(mo|mos)$')
use strict;
use warnings;

my @numerics = qw(LinearAlgebra Polynomials Optimization MathUtilities);
my @robotics = qw(Avionics Collision Control Estimation Geodesy LieGroups Marine
  Meshing MultiBodyLie NeuralNetworks Planning RigidBody SLAM Tests Vehicles Vision);
my %root = ((map { $_ => 'Numerics' } @numerics), (map { $_ => 'Robotics' } @robotics));
my $names = join '|', sort { length $b <=> length $a } keys %root;
my $numerics_names = join '|', @numerics;
my $robotics_names = join '|', @robotics;

for my $path (@ARGV) {
  next if $path =~ m{^modelica/(Numerics|Robotics)/package\.mo$};
  open my $in, '<', $path or die "$path: $!";
  local $/;
  my $text = <$in>;
  close $in;
  my $before = $text;
  my ($own_root) = $path =~ m{^modelica/(Numerics|Robotics)/};

  # A library's top file: `within;` becomes `within <Root>;`.
  if ($path =~ m{^modelica/(?:Numerics|Robotics)/[A-Za-z]+/package\.mo$}) {
    $text =~ s/^(\s*)within\s*;/$1within $own_root;/m;
  }
  # `within X...;`
  $text =~ s/\bwithin\s+($names)\b/"within $root{$1}.$1"/ge;
  # URIs `modelica://X...`: the authority is a dotted class path (MLS 13.5),
  # for a class reference and for a resource path alike.
  $text =~ s{modelica://($names)(?=[./"\\])}{"modelica://$root{$1}.$1"}ge;
  # OpenModelica scripts load the whole library.
  $text =~ s/\bloadModel\(\s*($names)\s*\)/"loadModel($root{$1})"/ge;
  # Global-scope references `.X` (MLS 5.3.3).
  $text =~ s/(?<![A-Za-z0-9_.])\.($names)(?=[.;\s,)])/".$root{$1}.$1"/ge;
  # Imports are looked up in the global scope (MLS 13.2.1), so every
  # imported name gains its root: `import X...;` and `import A = X...;`.
  $text =~ s/\bimport\s+($names)(?=\s*[.;])/"import $root{$1}.$1"/ge;
  $text =~ s/(\bimport\s+[A-Za-z_][A-Za-z0-9_]*\s*=\s*)($names)(?=\s*[.;])/"$1$root{$2}.$2"/ge;
  # Other qualified references `X.y` meant the top-level library X, and
  # gain its root, so every reference keeps one absolute spelling. A name
  # that the file itself binds (an import's last name or alias, or a class
  # it declares) shadowed the library there; those references keep their
  # spelling, and normal lookup (MLS 5.3) resolves them as before.
  my %bound;
  $bound{$1} = 1 while $text =~ /\bimport\s+[A-Za-z_][A-Za-z0-9_.]*\.([A-Za-z_][A-Za-z0-9_]*)\s*;/g;
  $bound{$1} = 1 while $text =~ /\bimport\s+([A-Za-z_][A-Za-z0-9_]*)\s*=/g;
  $bound{$1} = 1 while $text =~ /\b(?:package|model|block|function|record|class|connector|type)\s+([A-Za-z_][A-Za-z0-9_]*)/g;
  my $top = $path =~ m{^modelica/(?:Numerics|Robotics)/([A-Za-z]+)/} ? $1 : '';
  delete $bound{$top};
  my $free = join '|', grep { !$bound{$_} } sort { length $b <=> length $a } keys %root;
  $text =~ s/(?<![A-Za-z0-9_.\/])($free)(?=\.[A-Za-z_])/"$root{$1}.$1"/ge if $free ne '';
  # uses() annotations: libraries that are now subpackages of a root are no
  # longer separate libraries; Modelica(...) stays.
  $text =~ s{\buses\(([^()]*(?:\([^()]*\)[^()]*)*)\)}{
    my @entries = grep { $_ ne '' } map { s/^\s+|\s+$//gr } split /,(?![^()]*\))/, $1;
    my @kept = grep { !/^(?:$names|Numerics|Robotics)\.?\b/ } @entries;
    @kept ? 'uses(' . join(', ', @kept) . ')' : 'USES_REMOVED';
  }ge;
  # Drop an emptied `uses()` together with its separating comma.
  $text =~ s/USES_REMOVED\s*,\s*//g;
  $text =~ s/,\s*USES_REMOVED//g;
  $text =~ s/annotation\s*\(\s*USES_REMOVED\s*\)\s*;?//g;
  die "$path: an emptied uses() was left in place\n" if $text =~ /USES_REMOVED/;

  next if $text eq $before;
  open my $out, '>', $path or die "$path: $!";
  print $out $text;
  close $out;
}
