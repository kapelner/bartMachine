function data = loadLung(folder)
%LOADLUNG lung of the R package survival (LGPL, so not in the repository; Rdatasets calls it cancer): downloaded from the Rdatasets collection into
%   folder/downloaded the first time, and checked by its SHA-256 every time, since the numbers of the vignette are R's only for these very data.
%   The column ph.ecog is called ph_ecog here.
url = 'https://vincentarelbundock.github.io/Rdatasets/csv/survival/cancer.csv';
expected = '4045e3fee76936bb8bd9312243d7b81b36ed224a12800fcef12e8a361883cfb6';
path = fullfile(folder, 'downloaded', 'lung.csv');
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
