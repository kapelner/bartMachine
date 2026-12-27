function writeBytes(path, bytes)
% Writes the bytes of a model to a file
file = fopen(path, 'w');
if file < 0, error('bartmachine:file', 'cannot write %s', path); end
fwrite(file, bytes, 'uint8');
fclose(file);
end
