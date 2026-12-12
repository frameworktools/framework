<?php

// Run against the captured synthetic examples. No server or account required.
// php scripts/check-sharing-contract.php /path/to/framework-cloud /path/to/outputs

use App\Support\ArtifactRepresentation;

if ($argc !== 3 || !is_dir($argv[2]) || !is_file($argv[1].'/vendor/autoload.php')) {
    fwrite(STDERR, "Expected a Framework Cloud checkout with Composer dependencies and a capture directory.\n");
    exit(2);
}

require $argv[1].'/vendor/autoload.php';

$files = glob($argv[2].'/*.json');
$failures = 0;
foreach ($files as $file) {
    $json = file_get_contents($file);
    $source = json_decode($json, true, 64, JSON_THROW_ON_ERROR);
    $parsed = ArtifactRepresentation::parse($json);
    if ($parsed === null || ($parsed['truncated'] ?? false)) {
        fwrite(STDERR, basename($file)." rejected or truncated\n");
        ++$failures;
        continue;
    }

    if ($source['kind'] === 'dag') {
        continue;
    }

    if (count($source['metrics']) !== count($parsed['metrics']) ||
        count($source['tables']) !== count($parsed['tables'])) {
        fwrite(STDERR, basename($file)." changed table or metric count\n");
        ++$failures;
        continue;
    }

    foreach ($source['tables'] as $index => $table) {
        $result = $parsed['tables'][$index];
        if ($table['rows'] !== $result['rows'] || count($table['columns']) !== count($result['columns'])) {
            fwrite(STDERR, basename($file)." changed rows or column count in table ".($index + 1)."\n");
            ++$failures;
        }
    }
}

echo count($files)." documents, $failures failures\n";
exit($failures || !$files ? 1 : 0);
