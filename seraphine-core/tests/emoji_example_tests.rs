use std::fs::{read_dir, read_to_string};

use seraphine_core::{
    parser::parse,
    tokenizer::{tokenize_with_keyword_mode, KeywordMode},
};

#[test]
fn test_that_examples_parse() {
    for example_file in read_dir("../examples/emoji_keywords").unwrap() {
        let example_file = example_file.unwrap();
        let file_type = example_file.file_type().unwrap();
        if file_type.is_file() {
            let example_code = read_to_string(example_file.path()).unwrap();
            let tokens = tokenize_with_keyword_mode(&example_code, KeywordMode::Emoji).unwrap();
            parse(&tokens).unwrap();
        }
    }
}
