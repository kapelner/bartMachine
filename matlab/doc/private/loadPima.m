function data = loadPima(folder)
%LOADPIMA Pima.te of the R package MASS (GPL, so not in the repository): downloaded from the Rdatasets collection into folder/downloaded the
%   first time, and checked by its SHA-256 every time, since the numbers of the vignette are R's only for these very data.
url = 'https://vincentarelbundock.github.io/Rdatasets/csv/MASS/Pima.te.csv';
expected = 'b00bf6540cce6b6bc44ea65a149da3142b2039b37980dbcdf18d3750fc9db032';
path = fullfile(folder, 'downloaded', 'Pima.te.csv');
if ~exist(path, 'file')
    if ~exist(fullfile(folder, 'downloaded'), 'dir'), mkdir(fullfile(folder, 'downloaded')); end
    if exist('websave', 'file'), websave(path, url); else, urlwrite(url, path); end
end
digest = sha256(path);
if ~strcmp(digest, expected)
    error('vignette:data', '%s has changed: SHA-256 %s, expected %s', url, digest, expected);
end
data = readCsv(path, {'rownames'});
end
