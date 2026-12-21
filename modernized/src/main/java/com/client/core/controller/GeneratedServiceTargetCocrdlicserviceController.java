package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.GeneratedServiceTargetCocrdlicserviceRequest;
import com.client.core.dto.GeneratedServiceTargetCocrdlicserviceResponse;
import com.client.core.service.GeneratedServiceTargetCocrdlicserviceService;
import com.client.core.service.GeneratedServiceTargetCocrdlicserviceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: GeneratedServiceTargetCocrdlicserviceController
 *
 * RESTful HTTP boundary for modernized COBOL module: generated_service:TARGET_COCRDLICSERVICE
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/generated_service_target_cocrdlicservice")
@Tag(name = "GeneratedServiceTargetCocrdlicserviceController", description = "REST API Controller for generated_service:TARGET_COCRDLICSERVICE")
public class GeneratedServiceTargetCocrdlicserviceController {

    private final GeneratedServiceTargetCocrdlicserviceService service;

    public GeneratedServiceTargetCocrdlicserviceController(GeneratedServiceTargetCocrdlicserviceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies GeneratedServiceTargetCocrdlicserviceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/generatedservicetargetcocrdlicservice001")
    @Operation(summary = "Execute generated_service:TARGET_COCRDLICSERVICE Transaction Processing", description = "Endpoint invoking GeneratedServiceTargetCocrdlicserviceService#executeGeneratedServiceTargetCocrdlicservice001 (Rule BR-GENERATED_SERVICE:TARGET_COCRDLICSERVICE-001)")
    public ResponseEntity<GeneratedServiceTargetCocrdlicserviceResponse> handleGeneratedServiceTargetCocrdlicservice001(@Valid @RequestBody(required = false) GeneratedServiceTargetCocrdlicserviceRequest request) {
        log.info("REST POST /api/v1/core/generated_service_target_cocrdlicservice/generatedservicetargetcocrdlicservice001 invoked");
        GeneratedServiceTargetCocrdlicserviceResponse result = service.executeGeneratedServiceTargetCocrdlicservice001(request);
        return ResponseEntity.ok(result);
    }
}
