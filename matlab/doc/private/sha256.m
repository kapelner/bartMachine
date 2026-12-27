function digest = sha256(path)
%SHA256 The SHA-256 of a file, in hexadecimal: by Octave's hash(), or by Java in MATLAB, which has no hash().
if exist('OCTAVE_VERSION', 'builtin')
    fid = fopen(path, 'r'); bytes = fread(fid, Inf, 'uint8=>char')'; fclose(fid);
    digest = hash('sha256', bytes);
else
    fid = fopen(path, 'r'); bytes = fread(fid, Inf, '*uint8'); fclose(fid);
    md = java.security.MessageDigest.getInstance('SHA-256');
    raw = typecast(md.digest(bytes), 'uint8');
    digest = lower(reshape(dec2hex(raw, 2)', 1, []));
end
end
