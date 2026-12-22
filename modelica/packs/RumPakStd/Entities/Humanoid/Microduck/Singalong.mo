within RumPakStd.Entities.Humanoid.Microduck;
model Singalong "Causal key estimate and four-part accompaniment for microphone or line audio"
  input Real pitchEnergy[60]=zeros(60) "Linear amplitudes in semitone bands from MIDI 36 (C2) to 95 (B6)";
  input Real history[12]=zeros(12) "Previous long-term chroma";
  input Real elapsed(unit="s")=0.032 "Time since the preceding audio frame";
  input Real rms=0 "Input microphone RMS normalized to full scale";
  output Real chroma[12] "State for the next frame, C through B";
  output Real tonic "Estimated tonic, C = 0";
  output Real minor "0 major, 1 minor";
  output Real confidence "Difference between the best and second-best normalized profile correlation";
  output Real correlation "Best profile correlation";
  output Real voicing[4] "MIDI notes for bass, tenor, alto and soprano";
  output Real level "Accompaniment amplitude before per-singer gain";
  function analyse
    input Real pitchEnergy[60] "Linear amplitudes in semitone bands from MIDI 36 (C2) to 95 (B6)";
    input Real history[12] "Previous long-term chroma";
    input Real elapsed(unit="s") "Time since the preceding audio frame";
    input Real rms "Input microphone RMS normalized to full scale";
    output Real chroma[12] "State for the next frame, C through B";
    output Real tonic "Estimated tonic, C = 0";
    output Real minor "0 major, 1 minor";
    output Real confidence "Difference between the best and second-best normalized profile correlation";
    output Real correlation "Best profile correlation";
    output Real voicing[4] "MIDI notes for bass, tenor, alto and soprano";
    output Real level "Accompaniment amplitude before per-singer gain";
  protected
    constant Real majorProfile[12]={6.35,2.23,3.48,2.33,4.38,4.09,2.52,5.19,2.39,3.66,2.29,2.88};
    constant Real minorProfile[12]={6.33,2.68,3.52,5.38,2.60,3.53,2.54,4.75,3.98,2.69,3.34,3.17};
    Real instant[24],centered[12],total,decay,norm,spread,mean;
    Real profile[24],profileMean,profileNorm,score,best,second;
    Real chordScore,bestChord;
    Integer key,mode,root,third,bass;
    Real degree,interval;
  algorithm
    // Collapse five octaves, then retain a three-second chroma history.
    total:=0;
    for i in 1:12 loop
      instant[i]:=pitchEnergy[i]+pitchEnergy[i+12]+pitchEnergy[i+24]+pitchEnergy[i+36]+pitchEnergy[i+48];
      total:=total+instant[i];
    end for;
    norm:=1/max(1e-9,total);
    decay:=exp(-max(0.0,elapsed)/3);
    mean:=0;
    for i in 1:12 loop
      instant[i]:=instant[i]*norm;
      instant[i+12]:=instant[i];
      chroma[i]:=decay*history[i]+(1-decay)*instant[i];
      mean:=mean+chroma[i]/12;
    end for;
    spread:=0;
    for i in 1:12 loop
      centered[i]:=chroma[i]-mean;
      spread:=spread+centered[i]*centered[i];
    end for;
    spread:=sqrt(spread);
    norm:=1/max(1e-9,spread);

    // A doubled profile permits each rotation to use one contiguous window.
    best:=-2; second:=-2; key:=0; mode:=0;
    for scale in 1:2 loop
      profileMean:=0;
      for i in 1:12 loop
        profile[i]:=if scale==1 then majorProfile[i] else minorProfile[i];
        profileMean:=profileMean+profile[i]/12;
      end for;
      profileNorm:=0;
      for i in 1:12 loop
        profile[i]:=profile[i]-profileMean;
        profile[i+12]:=profile[i];
        profileNorm:=profileNorm+profile[i]*profile[i];
      end for;
      profileNorm:=norm/sqrt(max(1e-9,profileNorm));
      for candidate in 0:11 loop
        score:=0;
        for i in 1:12 loop
          score:=score+centered[i]*profile[i+12-candidate];
        end for;
        score:=score*profileNorm;
        if score>best then
          second:=best; best:=score; key:=candidate; mode:=scale-1;
        elseif score>second then
          second:=score;
        end if;
      end for;
    end for;
    tonic:=key; minor:=mode; confidence:=best-second; correlation:=best;

    // Score the six major/minor triads in the key against the current frame.
    bestChord:=-1; root:=0; third:=4;
    for i in 1:12 loop
      interval:=i-1-tonic+(if mode==1 then 9 else 0);
      degree:=if interval<0 then interval+12 elseif interval>=12 then interval-12 else interval;
      if degree==0 or degree==5 or degree==7 then
        chordScore:=instant[i]+instant[i+4]+instant[i+7];
        if chordScore>bestChord then bestChord:=chordScore; root:=i-1; third:=4; end if;
      elseif degree==2 or degree==4 or degree==9 then
        chordScore:=instant[i]+instant[i+3]+instant[i+7];
        if chordScore>bestChord then bestChord:=chordScore; root:=i-1; third:=3; end if;
      end if;
    end for;
    bass:=if root<7 then 48+root else 36+root;
    voicing:={bass,bass+7,bass+12+third,bass+24};
    level:=if rms<0.003 or best<0.4 or total<1e-7 or spread<0.012 then 0 else min(0.75,3*rms);
  end analyse;
equation
  (chroma,tonic,minor,confidence,correlation,voicing,level)=analyse(pitchEnergy,history,elapsed,rms);
  annotation(Documentation(info="<html><p>Pitch-class evidence is accumulated over three seconds and compared with all rotations of the Krumhansl–Kessler major and minor key profiles. Each update is a pure transformation of a fixed-size input frame and its previous chroma. The simulator supplies audio spectrum bands and renders the resulting notes with the MicroDuck voice.</p></html>"));
end Singalong;
